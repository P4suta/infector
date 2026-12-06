{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Char8
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Infector.Adapter.CampaignInterpreter (interpretProject)
import Infector.Core.CommandLine (RunOptions (..))
import Infector.Core.ManifestFile (decodeManifest)
import Infector.Core.MutableSources (testsBuildLibrary)
import Infector.Core.Pipeline (RunOutcome (CampaignCompleted))
import Infector.Core.Result
import Infector.Core.RunCampaign (runCampaignWithProofs, runCampaignWithWrapper)
import qualified Infector.Plugin as Plugin
import Infector.Protocol.Digest (DigestRejection (UppercaseDigit), parseDigest, renderDigest)
import Infector.Protocol.Json (Json (JsonString), renderJson)
import Infector.Protocol.Manifest
import Infector.Protocol.MutantIdentity (parseMutantId, renderMutantId)
import Infector.Protocol.Path (renderSourcePath)
import Infector.Protocol.Session (decodeSession, encodeSession, sessionDigest)
import Infector.Protocol.SourceText (sourceText, spanText)
import System.Directory (doesFileExist, findExecutable, makeAbsolute, withCurrentDirectory)
import System.Environment (getArgs, lookupEnv)
import System.FilePath (searchPathSeparator, (</>))

main :: IO ()
main = do
    [target, package, pluginPackage] <- getArgs
    expect "Cabal invoked the consumer as its test wrapper" Nothing =<< lookupEnv "INFECTOR_CAPTURE_DIR"
    Plugin.plugin `seq` mapM_ checkVerdict [(Failed, Witnessed, Killed), (Passed, Witnessed, Survived), (Failed, Unwitnessed, NotActivated)]
    let build = Plugin.renderDigest (Plugin.pluginBuild Plugin.identity)
    expect "plugin version" pluginPackage (Text.unpack ("infector-plugin-" <> Plugin.pluginVersion Plugin.identity))
    expect "plugin build digest" (Right build) (renderDigest <$> parseDigest build)
    checkManifest package
    description <- Bytes.readFile (target </> "eligibility.cabal")
    expect "suite depends on the main library" True (testsBuildLibrary description)
    let renameLibrary line = if line == "library" then "library helper" else line
    expect "suite depends on an absent main library" False (testsBuildLibrary (Char8.unlines (map renameLibrary (Char8.lines description))))
    wrapper <- findExecutable "infector" >>= maybe (fail "Missing infector build tool") makeAbsolute
    let run settings expected = do
            outcome <- withCurrentDirectory target (interpretProject (runCampaignWithWrapper wrapper searchPathSeparator settings))
            case outcome of
                Right (CampaignCompleted counts _) -> expect "campaign counts" (summarize expected) counts
                failure -> fail (show failure)
        options = RunOptions Nothing Nothing Nothing Nothing []
        token = "3675ea67442a428a"
    run options [Killed, Survived]
    identifier <- either (fail . show) pure (parseMutantId token)
    expect "mutation ID" token (renderMutantId identifier)
    expect "invalid mutation ID" (Left (UppercaseDigit 0 'A')) (parseMutantId "A675ea67442a428a")
    run options{optionMutant = Just identifier} [Survived]
    writeFile (target </> "src/Eligibility.hs") $
        unlines
            [ "module Eligibility (eligible) where"
            , "import Data.Type.Ord"
            , "eligible :: Int -> Int -> Bool"
            , "eligible age minimumAge = age >= minimumAge"
            ]
    run options [Killed, Survived]
    let counter = target </> "suite-launches"
    writeFile (target </> "src/Eligibility.hs") "module Eligibility where\nsame :: Bool -> Bool\nsame p = p && p\n"
    writeFile (target </> "test/Main.hs") (unlines ["module Main where", "import System.Exit (exitFailure)", "main = appendFile " <> show counter <> " \"launched\\n\" >> exitFailure"])
    certified <- either (fail . show) pure (parseMutantId "664ee28747796908")
    let selected = options{optionMutant = Just certified}
    withCurrentDirectory target $ do
        ordinary <- interpretProject (runCampaignWithWrapper wrapper searchPathSeparator selected)
        detailed <- interpretProject (runCampaignWithProofs wrapper searchPathSeparator selected)
        case ordinary of
            Right outcome@(CampaignCompleted counts _) -> do
                expect "certified replay" (summarize [Equivalent]) counts
                expect "public API verdicts" (Right (outcome, Map.singleton certified Equivalent)) detailed
            failure -> fail (show failure)
        expect "suite launched by a certified replay" False =<< doesFileExist counter
  where
    checkVerdict (ending, witness, expected) =
        expect "suite verdict" (Decided expected) (classifyMutant (Map.singleton ("suite" :: String) (Just (RunObservation ending witness))))

checkManifest :: FilePath -> IO ()
checkManifest package = do
    let fixtures = package </> "plugin/fixtures/contract"
    sessionBytes <- Bytes.readFile (fixtures </> "session.txt")
    session <- either (fail . show) pure (decodeSession sessionBytes)
    expect "session bytes" sessionBytes (encodeSession session)
    manifest <- Bytes.readFile (fixtures </> "manifest.json") >>= either (fail . show) pure . decodeManifest
    expect "manifest session" (sessionDigest sessionBytes) (manifestSession manifest)
    let path = renderSourcePath (sourceFilePath (manifestSource manifest))
    expect "reported source path" "\"src/Layout.hs\"\n" (renderJson (JsonString path))
    bytes <- Bytes.readFile (package </> "fixtures/e2e/plain" </> Text.unpack path)
    source <- maybe (fail "Invalid source text") pure (sourceText bytes)
    case manifestOutcome manifest of
        Instrumented details
            | first : _ <- instrumentationMutants details ->
                expect "reported operator" (Just (mutantOriginal first)) (spanText source (mutantSpan first))
        outcome -> fail (show outcome)

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label expected observed =
    unless (observed == expected) (fail (label <> " expected " <> show expected <> ", got " <> show observed))
