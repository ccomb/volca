{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module CLI.Repl (
    runRepl,

    -- * What a leaving session leaves behind
    ServerOwner (..),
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
import Control.Exception (IOException, SomeException, bracket, displayException, handle, try)
import Control.Monad (guard, when)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson (Value, withObject, (.:))
import qualified Data.Aeson
import Data.Aeson.Types (parseMaybe)
import Data.Char (isSpace)
import Data.IORef
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T
import Network.HTTP.Client (Manager)
import Network.URI (URI (..), URIAuth (..), parseAbsoluteURI)
import qualified Options.Applicative as OA
import System.Console.Haskeline
import System.Directory (getTemporaryDirectory)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.IO (IOMode (..), hFlush, openFile, stdout)
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getProcessExitCode, proc)
import Text.Read (readMaybe)

-- | REPL session state
data ReplState = ReplState
    { rsDb :: Maybe Text -- current --db selection (switchable via "use <db>")
    , rsFormat :: Maybe OutputFormat -- current format override (switchable via ":format")
    , rsServerPH :: Maybe ProcessHandle -- server process we started (Nothing if pre-existing)
    }

-- | Idle timeout in seconds after REPL exits (keeps server warm for quick reconnect)
replIdleTimeoutSeconds :: Int
replIdleTimeoutSeconds = 10

-- | Whether the server a session talked to is the one that session started.
data ServerOwner = StartedByThisRepl | FoundRunning
    deriving (Eq, Show)

{- | Who owns the server, read off the session as it ends rather than as it began:
@:server start@ and @:server stop@ both change the answer mid-session.
-}
ownerOf :: ReplState -> ServerOwner
ownerOf = maybe FoundRunning (const StartedByThisRepl) . rsServerPH

{- | The countdown a leaving session leaves running.

A server this REPL started is its own to end, and gets the grace period: long
enough to reconnect to, short enough not to outlive the session. Any other
server keeps exactly the countdown it was found running, which is none at all
for one started by hand, and that is what leaves it standing.
-}
idleOnExit :: ServerOwner -> Maybe Int -> Maybe Int
idleOnExit StartedByThisRepl _ = Just replIdleTimeoutSeconds
idleOnExit FoundRunning found = found

{- | Run the interactive REPL, auto-starting the server if needed. @host@ is the
address the configuration has a server listen on.
-}
runRepl :: Manager -> RemoteConfig -> GlobalOptions -> FilePath -> Text -> IO ()
runRepl mgr rc globalOpts cfgFile host = do
    mServerPH <- ensureServer
    stateRef <-
        newIORef
            ReplState
                { rsDb = dbName globalOpts
                , rsFormat = format globalOpts <|> Just Table
                , rsServerPH = mServerPH
                }
    -- Any countdown is held off while the REPL is connected, since a prompt
    -- nobody is typing at reads as inactivity, and 'idleOnExit' says what to
    -- leave running in its place.
    found <- cancelIdleTimeout mgr rc
    bracket (pure ()) (\_ -> restoreIdleTimeout stateRef found) $ \_ -> do
        putStrLn "Type :help for available commands, :quit to exit."
        runInputT (setComplete (completionFunc stateRef) defaultSettings) (loop stateRef)
  where
    -- \| Leave the server counting down whatever 'idleOnExit' names, or nothing.
    restoreIdleTimeout :: IORef ReplState -> Maybe Int -> IO ()
    restoreIdleTimeout stateRef found = do
        owner <- ownerOf <$> readIORef stateRef
        mapM_ (activateIdleTimeout mgr rc) (idleOnExit owner found)

    -- The process of the server when this session starts it. Without a server
    -- there is no session to open.
    ensureServer :: IO (Maybe ProcessHandle)
    ensureServer = do
        alive <- serverAnswers mgr rc
        if alive
            then Nothing <$ putStrLn ("Connected to " ++ rcBaseUrl rc)
            else startServer mgr rc globalOpts cfgFile host >>= maybe exitFailure (pure . Just)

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
        alive <- serverAnswers mgr rc
        if alive
            then
                apiPost mgr rc "/api/v1/shutdown" (Data.Aeson.object []) >>= \case
                    Left err -> putStrLn ("The server was not stopped. " ++ err)
                    Right _ -> do
                        modifyIORef stateRef $ \s -> s{rsServerPH = Nothing}
                        putStrLn "Server stopped."
            else putStrLn "Server is not running."
        return True
    dispatch stateRef [":server", "start"] = liftIO $ do
        alive <- serverAnswers mgr rc
        if alive
            then putStrLn $ "Server already running at " ++ rcBaseUrl rc
            else do
                started <- startServer mgr rc globalOpts cfgFile host
                modifyIORef stateRef $ \s -> s{rsServerPH = started}
        return True
    dispatch _ [":server", "status"] = liftIO $ do
        alive <- serverAnswers mgr rc
        putStrLn $
            if alive
                then "Server running at " ++ rcBaseUrl rc
                else "Server not reachable at " ++ rcBaseUrl rc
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

{- | Start a server and wait for it to answer. Its process is handed back while
there is one, and what went wrong is said on screen.
-}
startServer :: Manager -> RemoteConfig -> GlobalOptions -> FilePath -> Text -> IO (Maybe ProcessHandle)
startServer mgr rc globalOpts cfgFile host = case startablePort host (rcBaseUrl rc) of
    Nothing -> Nothing <$ putStrLn ("No server answers at " ++ rcBaseUrl rc ++ ". A session starts one only on this machine, over http.")
    Just port -> do
        putStr $ "Starting server at " ++ rcBaseUrl rc ++ "..."
        hFlush stdout
        (process, logFile) <- startServerProcess globalOpts cfgFile port
        waitForServer (serverAnswers mgr rc) (getProcessExitCode process) 120 >>= \case
            Answering -> Just process <$ putStrLn " ready."
            Exited _ -> Nothing <$ putStrLn ("\nThe server stopped before it answered. Its log says why: " ++ logFile)
            StillStarting -> Just process <$ putStrLn ("\nThe server does not answer yet, and is still running. Its log: " ++ logFile)

{- | Spawn the server as a background process, logging to a temp file.
No --idle-timeout here; the REPL activates it via API on exit.
-}
startServerProcess :: GlobalOptions -> FilePath -> Int -> IO (ProcessHandle, FilePath)
startServerProcess globalOpts cfgFile port = do
    exe <- getExecutablePath
    let args =
            ["--config", cfgFile, "server", "--port", show port]
                ++ maybe [] (\p -> ["--password", p]) (serverPassword globalOpts)
    tmpDir <- getTemporaryDirectory
    let logFile = tmpDir </> "volca-server.log"
    logHandle <- openFile logFile AppendMode
    (_, _, _, ph) <-
        createProcess
            (proc exe args)
                { std_out = UseHandle logHandle
                , std_err = UseHandle logHandle
                , create_group = True -- detach from REPL's process group
                , delegate_ctlc = False
                }
    putStr (" log: " ++ logFile ++ " ")
    hFlush stdout
    return (ph, logFile)

{- | The port to start a server on for it to answer at a URL, or 'Nothing' when
one started here would not: @host@ is the address the configuration has it
listen on, and it speaks plain http.
-}
startablePort :: Text -> String -> Maybe Int
startablePort host url = do
    uri <- parseAbsoluteURI url
    authority <- uriAuthority uri
    guard (uriScheme uri == "http:" && uriRegName authority `elem` listening)
    case uriPort authority of
        "" -> Just 80
        port -> readMaybe (drop 1 port)
  where
    listening :: [String]
    listening = if named `elem` loopback then loopback else [named]
    named :: String
    named = T.unpack (clientHost host)
    loopback :: [String]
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
activateIdleTimeout :: Manager -> RemoteConfig -> Int -> IO ()
activateIdleTimeout mgr rc seconds = do
    let url = "/api/v1/idle-timeout/" ++ show seconds
    apiPost mgr rc url (Data.Aeson.object []) >>= either (\err -> putStrLn ("The server was not told to stop. " ++ err)) (const (pure ()))

{- | Hold off any idle shutdown while the REPL is connected, and report the one
it cancelled so that the exit can put it back. A prompt nobody is typing at
counts as inactivity, so a session left open would otherwise be cut off under
its user.
-}
cancelIdleTimeout :: Manager -> RemoteConfig -> IO (Maybe Int)
cancelIdleTimeout mgr rc = do
    answer <- try (apiPost mgr rc "/api/v1/idle-timeout/0" (Data.Aeson.object [])) :: IO (Either SomeException (Either String Value))
    pure $ case answer of
        Right (Right value) -> cancelledSeconds value
        _ -> Nothing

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
