{-# LANGUAGE OverloadedStrings #-}

module BooleanProofTests (booleanProofTests) where

import Control.Monad (forM)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import GHC.Builtin.Types (falseDataCon, trueDataCon, trueDataConId)
import GHC.Core.ConLike (ConLike (RealDataCon))
import GHC.Data.FastString (fsLit)
import GHC.Hs (GhcTc, HsExpr (HsIf, HsVar, XExpr), LHsExpr, XXExprGhcTc (ConLikeTc))
import GHC.Parser.Annotation (HasAnnotation, noAnnSrcSpan)
import GHC.Types.SrcLoc (GenLocated (L), generatedSrcSpan, mkGeneralSrcSpan)
import GHC.Types.Var (varName)
import Harness.Workspace (Workspace (workspaceRoot), withWorkspace)
import Infector.Ghc.BooleanRegion (booleanRegion, regionInputs)
import Infector.Protocol.BooleanProof (ProofInput, certifies)
import Infector.Protocol.MutantIdentity (parseMutantId)
import Language.Haskell.Syntax.Extension (noExtField)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath ((</>))
import System.Process (callProcess, readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))

booleanProofTests :: TestTree
booleanProofTests = testGroup "Boolean proofs" (jointTest : map directTest ["-O0", "-O1"])

jointTest :: TestTree
jointTest = testCase "specializes two switches with one identity simultaneously" $ do
    key <- either (fail . show) pure (parseMutantId "0123456789abcdef")
    let lit :: Bool -> LHsExpr GhcTc
        lit value = located (XExpr (ConLikeTc (RealDataCon (if value then trueDataCon else falseDataCon)) [] []))
        branch :: LHsExpr GhcTc -> LHsExpr GhcTc -> LHsExpr GhcTc -> LHsExpr GhcTc
        branch p yes no = located (HsIf noExtField p yes no)
        switched :: Int -> LHsExpr GhcTc
        switched index = branch predicate (lit True) (lit False)
          where
            predicate :: LHsExpr GhcTc
            predicate = located (HsVar noExtField (L (noAnnSrcSpan (mkGeneralSrcSpan (fsLit ("infector switch " <> show index)))) trueDataConId))
        original = branch (lit False) (lit False) (lit False)
    region <- maybe (fail "unsupported original") pure (booleanRegion original)
    let inputs :: LHsExpr GhcTc -> [ProofInput]
        inputs = map snd . regionInputs (Map.singleton (varName trueDataConId) key) region
    certifies 1 (inputs (branch (switched 1) (lit False) (lit False))) @?= True
    certifies 1 (inputs (branch (lit False) (switched 1) (lit False))) @?= True
    certifies 2 (inputs (branch (switched 1) (switched 2) (lit False))) @?= False
  where
    located :: (HasAnnotation l) => a -> GenLocated l a
    located = L (noAnnSrcSpan generatedSrcSpan)

directTest :: String -> TestTree
directTest level = testCase ("observes direct source edits at " <> level) . withWorkspace $ \workspace -> do
    source <- TextIO.readFile ("fixtures" </> "switch" </> "boolean-proof" </> "Main.hs")
    let edited = Text.replace "a < b" "a <= b" . Text.replace "a + a < b" "a + a <= b" . Text.replace "a + 1 < a" "a < a - 1" . Text.replace "not (a > 0)" "a <= 0" . Text.replace "x < 1" "x <= 1" . Text.replace "code > 0x10FFFF" "code <= 0x10FFFF" . Text.replace "p && p" "p || p" . Text.replace "False && (p" "False || (p" . Text.replace "p && q" "q && p" . Text.replace "n + 0" "n - 0" . Text.replace "n + n < 1" "n + n <= 1" . Text.replace "n + 1 else n" "n - 1 else n"
        probes :: [[String]]
        probes = [["repeat", value] | value <- ["true", "false", "io", "error", "loop"]] <> [["mask", "io"], ["mask", "loop"], ["io", "error"]] <> [["offset", value] | value <- ["huge", "io", "error", "loop"]] <> [["boundary", value] | value <- ["huge", "negative", "zero"]] <> [["hidden", value] | value <- ["true", "false", "io", "loop"]]
        guardedProbes :: [[String]]
        guardedProbes = [["guard-min"], ["guard-order"], ["case-word"], ["case-equal"], ["character"], ["equal-char"], ["parity", "huge", "negative"], ["parity", "negative", "huge"], ["parity", "io", "zero"], ["parity", "zero", "error"], ["parity", "io", "error"], ["parity", "error", "io"], ["parity", "loop", "zero"], ["wrap"], ["nan"], ["shadow"], ["escape"]]
        observe :: String -> Text.Text -> [[String]] -> IO [Maybe String]
        observe label program inputs = do
            let root = workspaceRoot workspace
                exe = root </> label
                path = root </> "Main.hs"
            TextIO.writeFile path program
            callProcess "ghc" ["-v0", level, "-fforce-recomp", "-outputdir", root, "-o", exe, path]
            forM inputs $ \args -> do
                result <- timeout 1000000 (readProcessWithExitCode exe args "")
                case result of
                    Nothing -> pure Nothing
                    Just (code, out, err) -> assertEqual err ExitSuccess code >> pure (Just out)
        io, call :: Maybe String
        io = Just "IO user error (first payload)\n"
        call = Just "ErrorCall second payload\n"
        shared = [Just "True\n", Just "False\n", io, call, Nothing]
        integerAndBranch = [Just "True\n", io, call, Nothing, Just "False\n", Just "True\n", Just "True\n", Just "True\n", Just "True\n", io, Nothing]
        yes, no :: Maybe String
        yes = Just "True\n"
        no = Just "False\n"
        guarded = [no, yes, yes, no, yes, no, no, yes, io, call, io, call, Nothing]
    observe "original" source (probes <> guardedProbes) >>= (@?= shared <> [no, no, io] <> integerAndBranch <> guarded <> [yes, yes, no, no])
    observe "edited" (edited source) (probes <> guardedProbes) >>= (@?= shared <> [io, Nothing, call] <> integerAndBranch <> guarded <> [no, no, yes, yes])
    let negated = Text.replace "code > 0x10FFFF" "not (code > 0x10FFFF)" source
    observe "negated" negated [["escape"]] >>= (@?= [yes])
