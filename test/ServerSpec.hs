{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module ServerSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try)
import Data.Aeson (Object, Value (..), eitherDecode, (.:))
import Data.Aeson.Types (parseEither)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Char (isSpace)
import Data.List (dropWhileEnd, stripPrefix)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Client (Manager, defaultManagerSettings, httpLbs, method, newManager, parseRequest, requestHeaders, responseBody, responseHeaders, responseStatus, withResponse)
import Network.HTTP.Types (statusCode)
import Network.HTTP.Types.Header (hContentEncoding)
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), openFile)
import System.IO.Temp (withSystemTempDirectory)
import qualified System.Info as Info
import System.Process (CreateProcess (..), ProcessHandle, StdStream (..), createProcess, getProcessExitCode, interruptProcessGroupOf, proc, readProcess, waitForProcess)
import Test.Hspec
import Text.Read (readMaybe)

{- | Find the volca executable in the build directory.

Prefer the VOLCA_EXE env var when set – build.sh exports it after
`cabal list-bin` so the test does not have to spawn cabal again. The
fallback to `cabal list-bin exe:volca` keeps `cabal test` from the
project root working without extra setup. The shell-out path is the
one that hangs on Windows: cabal sees the project files as modified
and tries to re-configure under a build lock the parent `cabal test`
already holds, deadlocking until the runner kills the job.
-}
findVolcaExe :: IO FilePath
findVolcaExe = do
    envExe <- lookupEnv "VOLCA_EXE"
    exe <- case envExe of
        Just p | not (null p) -> return p
        _ -> do
            raw <- readProcess "cabal" ["list-bin", "exe:volca"] ""
            return (dropWhileEnd isSpace raw)
    exists <- doesFileExist exe
    if exists
        then return exe
        else error $ "volca executable not found at " ++ exe ++ ". Run 'cabal build' first."

-- | A minimal configuration: no database, no password.
minimalConfig :: String
minimalConfig = ""

{- | The same minimal config, declared read-only, with the operator's own
refusal message - so the specs below also prove that message crosses the
whole stack, TOML file to HTTP response.

A read-only instance is one many unrelated callers share, so none of them may
end it: both lifetime endpoints must refuse rather than obey.
-}
readOnlyConfig :: String
readOnlyConfig = "[hosting]\nread_only = true\nread_only_message = \"" ++ T.unpack operatorMessage ++ "\"\n"

-- | The sentence the operator configured in 'readOnlyConfig'.
operatorMessage :: Text
operatorMessage = "Ask the operator."

-- | A server under test, at the port the system gave it.
data Server = Server
    { srvProcess :: ProcessHandle
    , srvManager :: Manager
    , srvPort :: Int
    }

-- | Start a server on this configuration, run the action, end the server.
withServer :: String -> (Server -> IO a) -> IO a
withServer = withServerOn []

{- | The same, with options for the Haskell runtime.

Each server has a directory and a port of its own, so two runs of these specs
on one machine never write each other's configuration nor end each other's
server.
-}
withServerOn :: [String] -> String -> (Server -> IO a) -> IO a
withServerOn runtimeOptions config action = withSystemTempDirectory "volca-test-server" $ \dir -> do
    exe <- findVolcaExe
    mgr <- newManager defaultManagerSettings
    let cfgPath = dir </> "volca.toml"
        said = dir </> "stdout.log"
        args = ["+RTS"] ++ runtimeOptions ++ ["-RTS", "--config", cfgPath, "server", "--port", "0", "--desktop"]
    writeFile cfgPath config
    out <- openFile said WriteMode
    err <- openFile (dir </> "stderr.log") WriteMode
    let start = createProcess (proc exe args){std_out = UseHandle out, std_err = UseHandle err, create_group = True}
    bracket start (\(_, _, _, ph) -> cleanup ph) $ \(_, _, _, ph) ->
        waitForServer ph mgr said 30 >>= \case
            Just server -> action server
            Nothing -> do
                why <- readFile (dir </> "stderr.log")
                error $ "Server failed to start within timeout: " ++ why
  where
    cleanup :: ProcessHandle -> IO ()
    cleanup ph = do
        mCode <- getProcessExitCode ph
        case mCode of
            Nothing -> do
                interruptProcessGroupOf ph
                _ <- waitForProcess ph
                pure ()
            Just _ -> pure ()

-- | Poll until the server has said its port and answers on it, or timeout.
waitForServer :: ProcessHandle -> Manager -> FilePath -> Int -> IO (Maybe Server)
waitForServer _ _ _ 0 = pure Nothing
waitForServer ph mgr said remaining = do
    threadDelay 200000 -- 200ms
    ports <- mapMaybe (stripPrefix "VOLCA_PORT=") . lines <$> readFile said
    case mapMaybe readMaybe ports of
        port : _ -> do
            let server = Server{srvProcess = ph, srvManager = mgr, srvPort = port}
            alive <- isAlive server
            if alive then pure (Just server) else again
        [] -> again
  where
    again :: IO (Maybe Server)
    again = waitForServer ph mgr said (remaining - 1)

{- | Poll 'getProcessExitCode' until the process exits or budget runs out.
Returns the exit code if it exited within budget, 'Nothing' otherwise.
Budget is in 200ms ticks.

Why: shutdown is asynchronous – the endpoint returns immediately and the
RTS finishes teardown some hundreds of ms later. A fixed sleep is racy
on slow CI runners; polling lets the test pass as soon as the process
actually exits and bounds the worst case at a clear upper limit.

How to apply: probe the process, NOT the HTTP socket. Hitting @isAlive@
in a tight loop would count as activity and reset the idle timer the
@idle-timeout@ test depends on.
-}
waitForExit :: ProcessHandle -> Int -> IO (Maybe ExitCode)
waitForExit _ 0 = pure Nothing
waitForExit ph remaining = do
    mCode <- getProcessExitCode ph
    case mCode of
        Just _ -> pure mCode
        Nothing -> threadDelay 200000 >> waitForExit ph (remaining - 1)

-- | The address of a path on this server.
urlOf :: Server -> String -> String
urlOf server path = "http://127.0.0.1:" ++ show (srvPort server) ++ path

-- | Check if server is reachable
isAlive :: Server -> IO Bool
isAlive server = do
    result <- try $ do
        req <- parseRequest (urlOf server "/api/v1/db")
        resp <- httpLbs req (srvManager server)
        return $ statusCode (responseStatus resp)
    case result of
        Right code -> return (code < 500)
        Left (_ :: SomeException) -> return False

-- | POST to a server endpoint
postEndpoint :: Server -> String -> IO Int
postEndpoint server path = fst <$> postEndpointWithBody server path

-- | POST to a server endpoint, returning the status and the body text
postEndpointWithBody :: Server -> String -> IO (Int, Text)
postEndpointWithBody server path = do
    req0 <- parseRequest (urlOf server path)
    let req = req0{method = "POST", requestHeaders = [("Content-Type", "application/json")]}
    resp <- httpLbs req (srvManager server)
    return (statusCode (responseStatus resp), TE.decodeUtf8Lenient (BSL.toStrict (responseBody resp)))

-- | The JSON object a GET answers.
getObject :: Server -> String -> IO Object
getObject server path = do
    req <- parseRequest (urlOf server path)
    either fail pure . eitherDecode . responseBody =<< httpLbs req (srvManager server)

-- | The Content-Encoding a GET answers with, asking for gzip; only the headers are read.
encodingOf :: Server -> String -> IO (Maybe BS.ByteString)
encodingOf server path = do
    req0 <- parseRequest (urlOf server path)
    withResponse req0{requestHeaders = [("Accept-Encoding", "gzip")]} (srvManager server) $
        pure . lookup hContentEncoding . responseHeaders

{- | These specs spawn volca as a subprocess and tear it down with
interruptProcessGroupOf + waitForProcess. On Windows the terminate
signal does not unblock the running RTS reliably, so cleanup waits
forever and the whole suite stalls until the runner kills the job.
Skip the spawn-based specs there.
-}
spec :: Spec
spec
    | Info.os == "mingw32" =
        describe "Server lifecycle (skipped on Windows)" $
            it "subprocess teardown deadlocks on this platform" pending
    | otherwise = serverSpecs

serverSpecs :: Spec
serverSpecs = do
    describe "Server shutdown endpoint" $ do
        it "POST /api/v1/shutdown stops the server" $ do
            withServer minimalConfig $ \server -> do
                isAlive server `shouldReturn` True
                code <- postEndpoint server "/api/v1/shutdown"
                code `shouldBe` 200
                -- Poll for process exit, up to 5s (25 * 200ms).
                mCode <- waitForExit (srvProcess server) 25
                mCode `shouldBe` Just ExitSuccess
                isAlive server `shouldReturn` False

    describe "Compression" $
        it "compresses JSON for a client that accepts gzip, and leaves an event stream alone" $
            withServer minimalConfig $ \server -> do
                encodingOf server "/api/v1/openapi.json" `shouldReturn` Just "gzip"
                encodingOf server "/api/v1/logs/stream" `shouldReturn` Nothing

    describe "Memory" $ do
        it "says how much it holds of the most it may hold" $
            withServerOn ["-M3g"] minimalConfig $ \server -> do
                stats <- getObject server "/api/v1/stats"
                case parseEither (.: "memory") stats of
                    Left err -> expectationFailure err
                    Right memory -> do
                        parseEither (.: "limit_bytes") memory `shouldBe` Right (3 * 1024 ^ (3 :: Int) :: Integer)
                        parseEither (.: "close_to_limit") memory `shouldBe` Right False
                        parseEither (.: "held_bytes") memory `shouldSatisfy` either (const False) (> (0 :: Integer))

        it "has no limit to speak of when it was given none" $
            withServer minimalConfig $ \server -> do
                stats <- getObject server "/api/v1/stats"
                parseEither (.: "memory") stats `shouldBe` Right Null
                parseEither (.: "memory_used_bytes") stats `shouldSatisfy` either (const False) (> (0 :: Integer))

    describe "Read-only instance" $ do
        it "refuses to be shut down, and survives the attempt" $ do
            withServer readOnlyConfig $ \server -> do
                (code, body) <- postEndpointWithBody server "/api/v1/shutdown"
                code `shouldBe` 403
                body `shouldSatisfy` T.isInfixOf operatorMessage
                -- Give a shutdown that wrongly went through time to land.
                waitForExit (srvProcess server) 10 `shouldReturn` Nothing
                isAlive server `shouldReturn` True

        it "refuses to have an idle timeout armed on it" $ do
            withServer readOnlyConfig $ \server -> do
                code <- postEndpoint server "/api/v1/idle-timeout/2"
                code `shouldBe` 403
                -- Stay quiet past the timer that was refused, then check
                -- the process (not the socket, which would reset a timer).
                threadDelay 2200000
                waitForExit (srvProcess server) 10 `shouldReturn` Nothing

    describe "Server idle timeout" $ do
        it "POST /api/v1/idle-timeout/N shuts down after N seconds" $ do
            withServer minimalConfig $ \server -> do
                isAlive server `shouldReturn` True
                code <- postEndpoint server "/api/v1/idle-timeout/2"
                code `shouldBe` 200
                -- The idle timer resets on each HTTP hit, so the next
                -- check is the last activity before the quiet window.
                isAlive server `shouldReturn` True
                -- Then stay quiet for the full timer + a small grace,
                -- then poll the *process* (not the socket) for exit.
                -- Budget: 6s of polling after a 2s quiet window covers
                -- generous CI scheduling slop.
                threadDelay 2200000 -- 2.2s – let the 2s timer fire
                mCode <- waitForExit (srvProcess server) 30
                mCode `shouldBe` Just ExitSuccess

        it "POST /api/v1/idle-timeout/0 cancels timeout" $ do
            withServer minimalConfig $ \server -> do
                -- Activate 2s timeout then immediately cancel
                _ <- postEndpoint server "/api/v1/idle-timeout/2"
                _ <- postEndpoint server "/api/v1/idle-timeout/0"
                -- Wait longer than the timeout
                threadDelay 3500000 -- 3.5s
                -- Server should still be alive
                isAlive server `shouldReturn` True

        it "says what a cancellation took away, so a caller can put it back" $ do
            -- A client that only wants the countdown held off while it works
            -- has no other way to learn what was running: told nothing, it
            -- either leaves a server nobody owns running for ever or ends one
            -- its user started by hand.
            withServer minimalConfig $ \server -> do
                (_, nothingArmed) <- postEndpointWithBody server "/api/v1/idle-timeout/0"
                nothingArmed `shouldSatisfy` T.isInfixOf "\"cancelled\":0"
                _ <- postEndpoint server "/api/v1/idle-timeout/600"
                (_, armed) <- postEndpointWithBody server "/api/v1/idle-timeout/0"
                armed `shouldSatisfy` T.isInfixOf "\"cancelled\":600"
