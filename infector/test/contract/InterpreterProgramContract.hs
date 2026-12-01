{-# LANGUAGE OverloadedStrings #-}

-- | The contract of the campaign interpreter for whole programs, on a real temporary tree.
module InterpreterProgramContract (interpreterProgramTests) where

import Control.Monad (void)
import Data.ByteString (ByteString)
import Infector.Adapter.CampaignInterpreter (interpret)
import Infector.Core.CampaignProgram (
    Program,
    Step (DirectoryEntries, MakeDirectories, MakeNewDirectory, ReadFileBytes, WriteFileAtomically),
    abortLine,
    request,
 )
import InterpreterTree (namesIn, withBase)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

interpreterProgramTests :: TestTree
interpreterProgramTests =
    testGroup
        "programs"
        [ testCase "performs a program's requests in order and finishes with its value" programInOrder
        , testCase "stops at a request that it can't answer with that request's line, and performs no later request" programStops
        ]

{- | A program that makes a directory, a new directory below it, writes a file there, reads the file back, and asks for the new directory again.
Its value holds each answer in order, so a request performed twice or out of order changes it.
-}
programInOrder :: Assertion
programInOrder = withBase $ \base -> do
    let directory = base </> "x" </> "y"
        run = directory </> "run"
        file = run </> "file"
        program :: Program (Bool, Bool, Bool, Maybe ByteString, [FilePath])
        program = do
            request (MakeDirectories [directory] ())
            new <- request (MakeNewDirectory run id)
            written <- request (WriteFileAtomically file "bytes\n" id)
            bytes <- request (ReadFileBytes file id)
            again <- request (MakeNewDirectory run id)
            names <- request (DirectoryEntries run id)
            pure (new, again, written, bytes, names)
    result <- interpret program
    result @?= Right (True, False, True, Just "bytes\n", ["file"])

-- | A program that makes a directory, lists a missing directory, and would then make another directory.
programStops :: Assertion
programStops = withBase $ \base -> do
    let missing = base </> "missing"
        listing :: Step [FilePath]
        listing = DirectoryEntries missing id
        program :: Program ()
        program = do
            request (MakeDirectories [base </> "before"] ())
            void (request listing)
            request (MakeDirectories [base </> "after"] ())
    line <- maybe (assertFailure "expected the fixed line of a listing") pure (abortLine listing)
    result <- interpret program
    names <- namesIn base
    (result, names) @?= (Left line, ["before"])
