module BundledCampaign (bundledTests) where

import CabalShim (CabalInvocation (invocationArguments), CabalShim (shimDirectory), installCabalShim, recordedInvocations)
import CapturedRun (CapturedRun (runExitCode), describeRun, runCaptured)
import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Exception (throwIO)
import Control.Monad (unless)
import Data.ByteString.Char8 qualified as Bytes
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import FixtureTree (copyFixture)
import System.Directory (canonicalizePath, doesDirectoryExist, findExecutable, makeAbsolute)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure, testCase)

bundledTests :: TestTree
bundledTests =
    testGroup
        "bundled plugin"
        [ testCase "builds the bundled plugin without configuration" $
            withBundle $
                \_ _ run -> checkCampaign =<< run "project"
        , testCase "reuses one offline build across concurrent and warm runs" $
            withBundle $ \_ builds run -> do
                done <- newEmptyMVar
                _ <- forkFinally (run "first") (putMVar done)
                second <- run "second"
                first <- takeMVar done >>= either throwIO pure
                mapM_ checkCampaign [first, second]
                checkCampaign =<< run "first"
                count <- builds
                assertEqual "offline plugin builds" 1 count
        , testCase "concurrent campaigns in one checkout keep their builds and traces intact" $
            withBundle $ \scratch builds run -> do
                copyFixture ("fixtures" </> "e2e" </> "plain") (scratch </> "shared")
                let shim = scratch </> "cabal-shim" </> "cabal"
                    waitForBuild = doesDirectoryExist (scratch </> "first-build") >>= \ready -> unless ready (threadDelay 10000 >> waitForBuild)
                original <- Bytes.readFile shim
                Bytes.writeFile shim (Bytes.unlines [Bytes.pack "#!/bin/sh", Bytes.pack "case \" $* \" in *' --test-wrapper='*) if mkdir ../first-build 2>/dev/null; then sleep 4; fi;; esac", original])
                done <- newEmptyMVar
                _ <- forkFinally (run "shared") (putMVar done)
                assertEqual "first build started" (Just ()) =<< timeout 120000000 waitForBuild
                second <- run "shared"
                first <- takeMVar done >>= either throwIO pure
                mapM_ checkCampaign [first, second]
                assertEqual "offline plugin builds" 1 =<< builds
        , testCase "retries an interrupted build and reuses the successful attempt" $
            withBundle $ \scratch builds run -> do
                let script = scratch </> "cabal-shim" </> "cabal"
                original <- Bytes.readFile script
                Bytes.writeFile script (Bytes.unlines [Bytes.pack "#!/bin/sh", Bytes.pack "case \" $* \" in *' lib:infector-plugin '*) kill -KILL $$;; esac", original])
                failed <- run "first"
                assertEqual (describeRun failed) (ExitFailure 4) (runExitCode failed)
                Bytes.writeFile script original
                checkCampaign =<< run "first"
                checkCampaign =<< run "first"
                count <- builds
                assertEqual "completed plugin builds" 1 count
        ]

checkCampaign :: CapturedRun -> Assertion
checkCampaign run = assertEqual (describeRun run) (ExitFailure 1) (runExitCode run)

withBundle :: (FilePath -> IO Int -> (FilePath -> IO CapturedRun) -> Assertion) -> Assertion
withBundle action = withSystemTempDirectory "infector-bundled" $ \temporary -> do
    scratch <- canonicalizePath temporary
    infector <- executable "infector"
    cabal <- executable "cabal"
    shim <- installCabalShim cabal scratch
    inherited <- filter (\(name, _) -> name /= "XDG_CACHE_HOME" && not ("INFECTOR_" `isPrefixOf` name)) <$> getEnvironment
    let environment = ("PATH", shimDirectory shim <> ":" <> fromMaybe "" (lookup "PATH" inherited)) : ("XDG_CACHE_HOME", scratch </> "cache") : filter ((/= "PATH") . fst) inherited
        run name = do
            let project = scratch </> name
            exists <- doesDirectoryExist project
            unless exists $ copyFixture ("fixtures" </> "e2e" </> "plain") project
            runCaptured project infector ["run"] environment
        builds = length . filter (elem "lib:infector-plugin" . invocationArguments) <$> recordedInvocations shim
    action scratch builds run
  where
    executable :: String -> IO FilePath
    executable name = findExecutable name >>= maybe (assertFailure ("missing " <> name <> " executable")) makeAbsolute
