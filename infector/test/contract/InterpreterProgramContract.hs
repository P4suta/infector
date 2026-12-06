{-# LANGUAGE OverloadedStrings #-}

-- | The contract of the campaign interpreter for whole programs, on a real temporary tree.
module InterpreterProgramContract (interpreterProgramTests) where

import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as Bytes
import Infector.Adapter.CampaignInterpreter (interpret)
import Infector.Core.CampaignProgram (
    InterfaceEvidence (UnknownInterface, UsesManifest),
    Program,
    Step (DirectoryEntries, InterfaceUsesManifest, MakeDirectories, MakeNewDirectory, ReadFileBytes, ReadInterfaceEvidence, WriteFileAtomically),
    abortLine,
    request,
 )
import Infector.Protocol.Digest (fingerprintOf)
import InterpreterTree (namesIn, withBase)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

interpreterProgramTests :: TestTree
interpreterProgramTests =
    testGroup
        "programs"
        [ testCase "performs a program's requests in order and finishes with its value" programInOrder
        , testCase "stops at a request that it can't answer with that request's line, and performs no later request" programStops
        , testCase "reads both witnesses from one compiler invocation and reopens a changed interface" interfaceReads
        ]

interfaceReads :: Assertion
interfaceReads = withBase $ \base -> do
    let compiler = base </> "ghc"
        interface = base </> "Module.hi"
        manifest = interface <> ".infector.json"
        rules = interface <> ".infector-rules"
        entry path bytes = "           addDependentFile \"" <> path <> "\" " <> show (fingerprintOf bytes)
        header = unlines ["  usages: [", entry manifest "edits" <> ",", entry rules "rules" <> "]", "  orphan hash: end", "exports:"]
    writeFile compiler (unlines ["#!/bin/sh", "echo read >> \"$2.reads\"", "exec /bin/cat \"$2\""])
    setFileMode compiler 0o700
    writeFile interface header
    Bytes.writeFile manifest "edits"
    Bytes.writeFile rules "rules"
    result <- interpret $ do
        edits <- request (InterfaceUsesManifest compiler manifest "edits" id)
        scope <- request (ReadInterfaceEvidence compiler interface (Just (rules, "rules")) id)
        _ <- request (WriteFileAtomically interface "exports:\n" id)
        changed <- request (ReadInterfaceEvidence compiler interface (Just (rules, "rules")) id)
        pure (edits, scope, changed)
    result @?= Right (True, UsesManifest, UnknownInterface)
    invocations <- Bytes.readFile (interface <> ".reads")
    Bytes.lines invocations @?= ["read", "read"]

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
    result <- interpret program
    names <- namesIn base
    (result, names) @?= (Left (abortLine listing), ["before"])
