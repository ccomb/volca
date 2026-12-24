{-# LANGUAGE OverloadedStrings #-}

module ReplSpec (spec) where

import CLI.Client (RemoteConfig (..), newClientManager, serverAnswers)
import CLI.Repl (SessionServer (..), Startup (..), idleOnExit, keepSession, replArgs, replIdleTimeoutSeconds, startablePort, waitForServer)
import Control.Monad (forM_)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.List (isPrefixOf)
import System.Exit (ExitCode (..), exitFailure)
import Test.Hspec

spec :: Spec
spec = do
    describe "what a leaving REPL session leaves counting down" $ do
        it "ends a server it started itself, after the grace period" $
            idleOnExit (Started ()) `shouldBe` Just replIdleTimeoutSeconds

        it "asks nothing of a server it stopped" $
            idleOnExit (Stopped :: SessionServer ()) `shouldBe` Nothing

        it "leaves a server started by hand standing" $
            -- The one this is all for: nothing was counting down before the
            -- session, so nothing counts down after it, and the server the user
            -- started in another terminal survives the REPL being closed.
            idleOnExit (Found Nothing :: SessionServer ()) `shouldBe` Nothing

        it "puts back the countdown it found, rather than its own" $
            -- A server left counting down by an earlier REPL keeps going, so it
            -- does not outlive everyone; and a server started by hand with
            -- --idle-timeout keeps the timeout its user asked for, not ten seconds.
            idleOnExit (Found (Just 600) :: SessionServer ()) `shouldBe` Just 600

    describe "reading a line into arguments" $ do
        it "keeps a quoted name as one argument" $
            replArgs "activities --name \"tomato juice\"" `shouldBe` Right ["activities", "--name", "tomato juice"]

        it "reads single quotes the same way, and the other quote inside literally" $
            replArgs "activities --name 'the \"best\" juice'" `shouldBe` Right ["activities", "--name", "the \"best\" juice"]

        it "joins a quoted part to the word it touches" $
            replArgs "activities --name=\"tomato juice\"" `shouldBe` Right ["activities", "--name=tomato juice"]

        it "passes an empty quoted argument" $
            replArgs "activities --name \"\"" `shouldBe` Right ["activities", "--name", ""]

        it "leaves a backslash alone, as a Windows path needs" $
            replArgs "export C:\\data\\out.csv" `shouldBe` Right ["export", "C:\\data\\out.csv"]

        it "splits on any run of blanks, as before" $
            replArgs "  flow   abc \t activities " `shouldBe` Right ["flow", "abc", "activities"]

        it "reads an apostrophe inside a word as a letter" $
            replArgs "activities --name d'orange" `shouldBe` Right ["activities", "--name", "d'orange"]

        it "refuses a quote left open" $
            replArgs "activities --name \"tomato" `shouldBe` Left "Unterminated \" quote."

    describe "starting a server" $ do
        it "is offered where the configuration has one listen, whatever name this machine is given" $ do
            startablePort "127.0.0.1" "http://localhost:9000" `shouldBe` Just 9000
            startablePort "0.0.0.0" "http://127.0.0.1:9000" `shouldBe` Just 9000
            startablePort "192.168.1.5" "http://192.168.1.5" `shouldBe` Just 80
            startablePort "::1" "http://[::1]:9000" `shouldBe` Just 9000
            startablePort "127.0.0.1" "HTTP://LOCALHOST:9000" `shouldBe` Just 9000
        it "is not offered for another machine, nor over https" $ do
            startablePort "127.0.0.1" "http://volca.example:8080" `shouldBe` Nothing
            startablePort "192.168.1.5" "http://localhost:8080" `shouldBe` Nothing
            startablePort "127.0.0.1" "https://localhost:8443" `shouldBe` Nothing
        it "ends when the server answers" $ do
            asked <- newIORef (0 :: Int)
            waitForServer ((>= 2) <$> atomicModifyIORef' asked (\n -> (n + 1, n + 1))) (pure Nothing) 5 `shouldReturn` Answering
        it "ends when its process does, before the wait is over" $
            waitForServer (pure False) (pure (Just (ExitFailure 1))) 5 `shouldReturn` Exited (ExitFailure 1)
        it "does not call a silent server ready" $
            waitForServer (pure False) (pure Nothing) 1 `shouldReturn` StillStarting
        it "says why an address gives no answer" $ do
            manager <- newClientManager
            forM_ [("http://127.0.0.1:1", "Cannot connect"), ("https://127.0.0.1:1", "Cannot"), ("localhost:8080", "Invalid URL")] $ \(url, reason) ->
                serverAnswers manager (RemoteConfig url Nothing) >>= (`shouldSatisfy` either (reason `isPrefixOf`) (const False))

    describe "running a line" $ do
        it "keeps the session going when a file cannot be read" $
            keepSession (readFile "test-data/no-such-file.json" >>= putStrLn) `shouldReturn` ()

        it "keeps the session going when a command exits on its error" $
            -- A command reports its error and exits; before, that exit ended
            -- the whole REPL over one mistyped identifier.
            keepSession exitFailure `shouldReturn` ()
