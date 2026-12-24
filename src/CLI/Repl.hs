{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module CLI.Repl (
    runRepl,
    LocalServer (..),

    -- * What a leaving session leaves behind
    SessionServer (..),
    idleOnExit,
    replIdleTimeoutSeconds,

    -- * Reading a line
    replArgs,

    -- * Running a line
    keepSession,

    -- * Starting a server
    Startup (..),
    waitForServer,
    startablePort,
) where

import CLI.Client (RemoteConfig (..), apiPost, executeRemoteCommand, serverAnswers)
import CLI.Parser (commandParser)
import CLI.Types
import Config (clientHost)
import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, bracket, displayException, handle)
import Control.Monad (forM_, guard, void, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, withObject, (.:))
import qualified Data.Aeson
import Data.Aeson.Types (parseMaybe)
import Data.Bool (bool)
import Data.Char (isSpace)
import Data.Either (isRight)
import Data.IORef
import Data.List (isPrefixOf)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Network.HTTP.Client (Manager, host, parseRequest, port, secure)
import qualified Options.Applicative as OA
import System.Console.Haskeline
import System.Directory (getTemporaryDirectory)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (IOMode (..), hFlush, openFile, stdout)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getProcessExitCode, proc, terminateProcess, waitForProcess)

-- | REPL session state
data ReplState = ReplState
    { rsDb :: Maybe Text -- current --db selection (switchable via "use <db>")
    , rsFormat :: Maybe OutputFormat -- current format override (switchable via ":format")
    , rsServer :: SessionServer ProcessHandle
    }

-- | What a server started here runs on.
data LocalServer = LocalServer
    { lsConfigFile :: FilePath
    , lsHost :: Text
    -- ^ The address the configuration has it listen on.
    }

-- | Idle timeout in seconds after REPL exits (keeps server warm for quick reconnect)
replIdleTimeoutSeconds :: Int
replIdleTimeoutSeconds = 10

-- | The server a session talks to, which @:server start@ and @:server stop@ change.
data SessionServer process
    = -- | Started by this session, whose process it holds.
      Started process
    | -- | Found running, with the countdown it was found with, held off while the session lasts.
      Found (Maybe Int)
    | -- | Stopped by this session.
      Stopped
    deriving (Eq, Show)

{- | The countdown a leaving session leaves running.

A server this REPL started is its own to end, and gets the grace period: long
enough to reconnect to, short enough not to outlive the session. Any other
server keeps exactly the countdown it was found running, which is none at all
for one started by hand, and that is what leaves it standing.
-}
idleOnExit :: SessionServer process -> Maybe Int
idleOnExit (Started _) = Just replIdleTimeoutSeconds
idleOnExit (Found countdown) = countdown
idleOnExit Stopped = Nothing

-- | Run the interactive REPL, auto-starting the server if needed.
runRepl :: Manager -> RemoteConfig -> GlobalOptions -> LocalServer -> IO ()
runRepl mgr rc globalOpts local = do
    server <- ensureServer
    stateRef <-
        newIORef
            ReplState
                { rsDb = dbName globalOpts
                , rsFormat = format globalOpts <|> Just Table
                , rsServer = server
                }
    bracket (pure ()) (\_ -> leave . rsServer =<< readIORef stateRef) $ \_ -> do
        putStrLn "Type :help for available commands, :quit to exit."
        runInputT (setComplete (completionFunc stateRef) defaultSettings) (loop stateRef)
  where
    -- Leave the server counting down whatever 'idleOnExit' names, or nothing.
    -- One of this session's that does not take the request is ended, since
    -- nobody else would.
    leave :: SessionServer ProcessHandle -> IO ()
    leave server = forM_ (idleOnExit server) $ \seconds ->
        activateIdleTimeout mgr rc seconds >>= \case
            Right () -> pure ()
            Left err -> case server of
                Started process -> stillRuns process >>= flip when (endProcess process >> putStrLn "The server this session started was ended.")
                _ -> putStrLn ("The server was left without its idle countdown. " ++ err)

    -- Without a server there is no session to open. Any countdown is held off
    -- while the REPL is connected, since a prompt nobody is typing at reads as
    -- inactivity.
    ensureServer :: IO (SessionServer ProcessHandle)
    ensureServer =
        serverAnswers mgr rc >>= \case
            Right () -> do
                putStrLn ("Connected to " ++ rcBaseUrl rc)
                Found <$> cancelIdleTimeout mgr rc
            Left why -> startServer why >>= maybe exitFailure (pure . Started)

    -- Start a server, which did not answer for the reason given, and wait for
    -- it to answer. Its process is handed back while there is one, and what
    -- went wrong is said on screen.
    startServer :: String -> IO (Maybe ProcessHandle)
    startServer why = case startablePort (lsHost local) (rcBaseUrl rc) of
        Nothing -> Nothing <$ putStrLn (why ++ "\nA session starts a server only on this machine, over http, at the address its configuration names.")
        Just port -> do
            logFile <- (</> "volca-server.log") <$> getTemporaryDirectory
            putStr ("Starting server at " ++ rcBaseUrl rc ++ ", log: " ++ logFile ++ " ")
            hFlush stdout
            process <- startServerProcess logFile port
            waitForServer (isRight <$> serverAnswers mgr rc) (getProcessExitCode process) 120 >>= \case
                Answering -> Just process <$ putStrLn " ready."
                Exited _ -> Nothing <$ putStrLn "\nThe server stopped before it answered. Its log says why."
                StillStarting -> Just process <$ putStrLn "\nThe server does not answer yet, and is still running."

    -- Spawn the server as a background process, logging to a file.
    -- No --idle-timeout here; the REPL activates it via API on exit.
    startServerProcess :: FilePath -> Int -> IO ProcessHandle
    startServerProcess logFile port = do
        exe <- getExecutablePath
        logHandle <- openFile logFile AppendMode
        let args =
                ["--config", lsConfigFile local, "server", "--port", show port]
                    ++ maybe [] (\p -> ["--password", p]) (serverPassword globalOpts)
        (_, _, _, process) <-
            createProcess
                (proc exe args)
                    { std_out = UseHandle logHandle
                    , std_err = UseHandle logHandle
                    , create_group = True -- detach from REPL's process group
                    , delegate_ctlc = False
                    }
        pure process

    -- The process of the server this session started, while it runs.
    ownProcess :: IORef ReplState -> IO (Maybe ProcessHandle)
    ownProcess stateRef =
        (rsServer <$> readIORef stateRef) >>= \case
            Started process -> bool Nothing (Just process) <$> stillRuns process
            _ -> pure Nothing

    setServer :: IORef ReplState -> SessionServer ProcessHandle -> IO ()
    setServer stateRef server = modifyIORef stateRef $ \s -> s{rsServer = server}

    loop stateRef = do
        st <- liftIO $ readIORef stateRef
        let prompt = "volca" ++ maybe "" (\db -> "[" ++ T.unpack db ++ "]") (rsDb st) ++ "> "
        minput <- getInputLine prompt
        case minput of
            Nothing -> return () -- Ctrl+D
            Just input -> do
                cont <- either (\err -> liftIO (putStrLn err) >> pure True) (dispatch stateRef) (replArgs input)
                when cont $ loop stateRef

    dispatch _ [] = return True
    dispatch _ [":quit"] = return False
    dispatch _ [":q"] = return False
    dispatch _ [":help"] = liftIO printHelp >> return True
    dispatch _ (":help" : _) = liftIO printHelp >> return True
    dispatch _ ["help"] = liftIO printHelp >> return True
    dispatch stateRef ["use", dbArg] = liftIO $ do
        modifyIORef stateRef $ \s -> s{rsDb = Just (T.pack dbArg)}
        putStrLn $ "Switched to database: " ++ dbArg
        return True
    dispatch stateRef [":format", fmtArg] = liftIO $ case parseOutputFormat fmtArg of
        Just fmt -> do
            modifyIORef stateRef $ \s -> s{rsFormat = Just fmt}
            putStrLn $ "Format: " ++ fmtArg
            return True
        Nothing -> putStrLn "Valid formats: json, pretty, table, csv" >> return True
    dispatch stateRef [":server", "stop"] = liftIO $ do
        answer <- apiPost mgr rc "/api/v1/shutdown" (Data.Aeson.object [])
        own <- ownProcess stateRef
        case (answer, own) of
            (Right _, _) -> setServer stateRef Stopped >> putStrLn "Server stopped."
            -- One that is still loading, or refuses the password, takes no request.
            (Left _, Just process) -> do
                endProcess process
                setServer stateRef Stopped
                putStrLn "Server stopped: its process was ended."
            (Left err, Nothing) -> putStrLn ("The server was not stopped. " ++ err)
        return True
    dispatch stateRef [":server", "start"] = liftIO $ do
        answer <- serverAnswers mgr rc
        own <- ownProcess stateRef
        case (answer, own) of
            (Right (), _) -> putStrLn $ "Server already running at " ++ rcBaseUrl rc
            (Left _, Just _) -> putStrLn "The server this session started is still running, and does not answer yet. :server stop ends it."
            (Left why, Nothing) -> startServer why >>= mapM_ (setServer stateRef . Started)
        return True
    dispatch _ [":server", "status"] = liftIO $ do
        answer <- serverAnswers mgr rc
        putStrLn $ either id (const ("Server running at " ++ rcBaseUrl rc)) answer
        return True
    -- A session command with the wrong arguments is not the engine's to
    -- judge: its usage lists none of them, and :help does.
    dispatch _ (t : _)
        | t == "use" || ":" `isPrefixOf` t = liftIO (putStrLn unknownCommand) >> return True
    dispatch stateRef tokens = liftIO $ do
        st <- readIORef stateRef
        let opts = globalOpts{dbName = rsDb st, format = rsFormat st}
        case OA.execParserPure OA.defaultPrefs (OA.info (commandParser OA.<**> OA.helper) mempty) tokens of
            OA.Success cmd -> keepSession (executeRemoteCommand mgr rc opts cmd)
            OA.CompletionInvoked _ -> putStrLn unknownCommand
            -- A parser answers --help and a mistyped line alike by failing
            -- with the text to show: the help itself, or what was wrong and
            -- the usage of the command. Both are what the user needs to read.
            OA.Failure failure -> putStrLn (fst (OA.renderFailure failure "volca"))
        return True

    unknownCommand = "Unknown command. Type :help for usage."

{- | Run one command without letting its failure end the session. A command
reports its error and exits, which is right for a single call from a shell
and ended the whole REPL here over one mistyped identifier. The error is
already on screen when the exit arrives, so it only has to be stopped. A file
that cannot be read or written has nothing on screen yet.
-}
keepSession :: IO () -> IO ()
keepSession = handle unusableFile . handle reported
  where
    reported :: ExitCode -> IO ()
    reported _ = pure ()
    unusableFile :: IOException -> IO ()
    unusableFile = putStrLn . displayException

{- | Split a REPL line into arguments the way a shell does, so that
@activities --name "tomato juice"@ passes one name and not two words.
Double and single quotes group where an argument or an option's value
begins, and stand literally inside a word or inside the other kind. Backslash is not an escape: it is a path separator on
Windows, and a REPL argument can be a file path. A quote
left open has no one reading, so the line is refused rather than run.
-}
replArgs :: String -> Either String [String]
replArgs = between []
  where
    between :: [String] -> String -> Either String [String]
    between done s = case dropWhile isSpace s of
        [] -> Right (reverse done)
        rest -> word done "" rest

    -- The word being read is kept reversed; a quoted part may be empty,
    -- which is how @--name ""@ passes an empty argument.
    word :: [String] -> String -> String -> Either String [String]
    word done cur [] = Right (reverse (reverse cur : done))
    word done cur (c : rest)
        | isSpace c = between (reverse cur : done) rest
        | c == '"' || c == '\'', opensQuote cur = quoted c done cur rest
        | otherwise = word done (c : cur) rest

    -- A quote opens only where an argument or an option's value begins, so
    -- the apostrophe inside @d'orange@ stays a letter of the name.
    opensQuote :: String -> Bool
    opensQuote cur = case cur of
        [] -> True
        '=' : _ -> True
        _ -> False

    quoted :: Char -> [String] -> String -> String -> Either String [String]
    quoted q done cur s = case break (== q) s of
        (_, []) -> Left ("Unterminated " ++ [q] ++ " quote.")
        (inside, _ : rest) -> word done (reverse inside ++ cur) rest

-- | What became of a server the session started.
data Startup
    = Answering
    | Exited ExitCode
    | -- | Neither answering nor gone when the wait ended.
      StillStarting
    deriving (Eq, Show)

stillRuns :: ProcessHandle -> IO Bool
stillRuns = fmap isNothing . getProcessExitCode

-- | End a process and wait until it is gone, so that its port is free again.
endProcess :: ProcessHandle -> IO ()
endProcess process = terminateProcess process >> void (waitForProcess process)

{- | The port to start a server on for it to answer at a URL, or 'Nothing' when
one started here would not: @listensOn@ is the address the configuration has it
listen on, and it speaks plain http.
-}
startablePort :: Text -> String -> Maybe Int
startablePort listensOn url = do
    request <- parseRequest url
    let named = T.dropAround (`elem` ("[]" :: String)) (T.toLower (T.decodeUtf8Lenient (host request)))
    guard (not (secure request) && named `elem` names)
    pure (port request)
  where
    names :: [Text]
    names = if clientHost listensOn `elem` loopback then loopback else [clientHost listensOn]
    loopback :: [Text]
    loopback = ["localhost", "127.0.0.1"]

{- | Ask twice a second, at most @tries@ times, whether the server answers and
whether its process has ended, with a dot for each time neither is so.
-}
waitForServer :: IO Bool -> IO (Maybe ExitCode) -> Int -> IO Startup
waitForServer answers ended = go
  where
    go :: Int -> IO Startup
    go tries
        | tries <= 0 = pure StillStarting
        | otherwise = do
            threadDelay 500000
            alive <- answers
            if alive
                then pure Answering
                else ended >>= maybe (putChar '.' >> hFlush stdout >> go (tries - 1)) (pure . Exited)

-- | Ask the server to shut down after @seconds@ of inactivity.
activateIdleTimeout :: Manager -> RemoteConfig -> Int -> IO (Either String ())
activateIdleTimeout mgr rc seconds =
    void <$> apiPost mgr rc ("/api/v1/idle-timeout/" ++ show seconds) (Data.Aeson.object [])

{- | Hold off any idle shutdown while the REPL is connected, and report the one
it cancelled so that the exit can put it back. A prompt nobody is typing at
counts as inactivity, so a session left open would otherwise be cut off under
its user.
-}
cancelIdleTimeout :: Manager -> RemoteConfig -> IO (Maybe Int)
cancelIdleTimeout mgr rc =
    apiPost mgr rc "/api/v1/idle-timeout/0" (Data.Aeson.object []) >>= \case
        Right value -> pure (cancelledSeconds value)
        Left err -> Nothing <$ putStrLn ("The server may stop while this session is idle. " ++ err)

-- | The timeout a cancellation says it took away, when it took one away.
cancelledSeconds :: Value -> Maybe Int
cancelledSeconds value = case parseMaybe (withObject "cancel" (.: "cancelled")) value of
    Just seconds | seconds > 0 -> Just seconds
    _ -> Nothing

-- | Tab completion for command names and flags
completionFunc :: IORef ReplState -> CompletionFunc IO
completionFunc _stateRef = completeWord Nothing " \t" $ \prefix ->
    return [simpleCompletion c | c <- allCompletions, prefix `isPrefixOf` c]

allCompletions :: [String]
allCompletions = commands ++ flags
  where
    commands =
        [ "activity"
        , "inventory"
        , "tree"
        , "supply-chain"
        , "consumers"
        , "path-to"
        , "contributing-flows"
        , "contributing-activities"
        , "explain-cf"
        , "flow"
        , "activities"
        , "flows"
        , "impacts"
        , "database"
        , "method"
        , "methods"
        , "synonyms"
        , "compartment-mappings"
        , "units"
        , "flow-mapping"
        , "quality-report"
        , "computed-quality-report"
        , "use"
        , ":format"
        , ":help"
        , ":quit"
        , ":server"
        , "stop"
        , "start"
        , "status"
        ]
    flags =
        [ "--name"
        , "--geo"
        , "--product"
        , "--limit"
        , "--offset"
        , "--query"
        , "--lang"
        , "--method"
        , "--format"
        , "--db"
        , "--matched"
        , "--uncharacterized"
        , "--collection"
        , "--max-depth"
        , "--min-quantity"
        , "--exclude-long-term"
        , "json"
        , "pretty"
        , "table"
        , "csv"
        , "list"
        , "upload"
        , "delete"
        , "activities"
        ]

printHelp :: IO ()
printHelp = do
    putStrLn "Commands:"
    putStrLn "  activity UUID               Process info"
    putStrLn "  inventory UUID              Life cycle inventory"
    putStrLn "  tree UUID                   Upstream processes as a tree"
    putStrLn "  supply-chain UUID           Upstream processes [--name --geo --product --max-depth --min-quantity --limit]"
    putStrLn "  consumers UUID              Consumers, the processes that use what it makes [--name --geo --product --max-depth --limit]"
    putStrLn "  path-to UUID NAME           Shortest upstream path to a process whose name matches"
    putStrLn "  flow FLOW_ID [activities]   Flow info"
    putStrLn "  activities [--name X]       Search processes"
    putStrLn "  flows [--query X]           Search flows"
    putStrLn "  impacts UUID --method M     Impact assessment (LCIA): an impact category, by UUID or name, or a method collection"
    putStrLn "  contributing-flows UUID --method M       Emissions and resources behind one impact category's score [--limit --exclude-long-term]"
    putStrLn "  contributing-activities UUID --method M  Upstream processes behind one impact category's score [--limit --exclude-long-term]"
    putStrLn "  explain-cf FLOW_ID --method M            How a flow met, or missed, the impact category's factor"
    putStrLn "  flow-mapping IMPACT_CATEGORY_UUID  Flow mapping coverage [--matched|--uncharacterized] [--collection NAME]"
    putStrLn "  quality-report              What is malformed in the database"
    putStrLn "  computed-quality-report     What the database computes, judged against its own norms"
    putStrLn "  database [list|upload|delete]"
    putStrLn "  method [list|upload|delete]"
    putStrLn "  methods                    List the impact categories of the loaded method collections"
    putStrLn "  synonyms                   List synonym sources"
    putStrLn "  units                      List unit definitions"
    putStrLn ""
    putStrLn "Session:"
    putStrLn "  use <db-name>              Switch database"
    putStrLn "  :format json|pretty|table|csv  Switch output format"
    putStrLn "  :server stop               Stop the server"
    putStrLn "  :server start              Start the server"
    putStrLn "  :server status             Check server status"
    putStrLn "  :help                      This help"
    putStrLn ("  :quit / Ctrl+D             Exit (a server this session started stops after " ++ show replIdleTimeoutSeconds ++ " s)")
    putStrLn ""
    putStrLn "Quote an argument that holds spaces: activities --name \"tomato juice\""
    hFlush stdout
