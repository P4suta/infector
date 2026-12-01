{-# LANGUAGE OverloadedStrings #-}

{- | The interpreter of the campaign program, which answers each request with the real file system and real processes.
It decides nothing, since every choice and the order of every step live in the program.
'perform' answers one request, and 'interpret' performs a program's requests in order.

A request that the interpreter can't answer gives exactly its @abortLine@ and never the text of the operating system's error.
A request whose answer carries its failure never gives such a line.
Asynchronous exceptions pass through, so an interruption still reaches the caller.

Four requests stay stubs: @EnvironmentEntries@, @CanonicalWorkingDirectory@, @ExecutablePath@, and @RunCabal@.
A stub touches nothing: the first three give their fixed line, and @RunCabal@ answers that cabal didn't start.
They read or change the state of the process itself, so the contract suite never performs them.
-}
module Infector.Adapter.CampaignInterpreter (
    perform,
    interpret,
) where

import Data.Text (Text)
import Infector.Core.CampaignProgram (
    Program,
    Step (
        CanonicalPath,
        CanonicalWorkingDirectory,
        DirectoryEntries,
        EnvironmentEntries,
        ExecutablePath,
        ExistingRegularFiles,
        MakeDirectories,
        MakeNewDirectory,
        RandomBytes,
        ReadFileBytes,
        RegularFilesBelow,
        RegularFilesIn,
        RemoveRuns,
        RunCabal,
        RunSuite,
        WriteFileAtomically
    ),
    abortLine,
 )

{- | The answer to one request, or the request's fixed line when the interpreter can't answer it.
The stub touches nothing: each request with a fixed line gives it, and each other request gives the answer of a failure.
-}
perform :: Step next -> IO (Either Text next)
perform step = pure $ case step of
    CanonicalWorkingDirectory _ -> aborted
    RegularFilesIn{} -> aborted
    ReadFileBytes _ continue -> Right (continue Nothing)
    ExistingRegularFiles{} -> aborted
    CanonicalPath{} -> aborted
    EnvironmentEntries _ -> aborted
    RandomBytes{} -> aborted
    ExecutablePath _ -> aborted
    MakeDirectories{} -> aborted
    MakeNewDirectory{} -> aborted
    RemoveRuns{} -> aborted
    WriteFileAtomically _ _ continue -> Right (continue False)
    RunCabal _ _ _ continue -> Right (continue Nothing)
    DirectoryEntries{} -> aborted
    RegularFilesBelow{} -> aborted
    RunSuite _ _ _ continue -> Right (continue Nothing)
  where
    aborted :: Either Text next
    aborted = maybe (Left "infector: unexpected failure") Left (abortLine step)

{- | The program's value after its requests in order, or the fixed line of the first request that the interpreter couldn't answer.
No request runs after that one.
The stub performs no request.
-}
interpret :: Program a -> IO (Either Text a)
interpret _ = pure (Left "infector: unexpected failure")
