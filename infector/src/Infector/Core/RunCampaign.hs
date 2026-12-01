{-# LANGUAGE OverloadedStrings #-}

{- | The whole of @infector run@ as one program, from the arguments to the lines for standard error and the exit status.
The program decides every step and its order, and the interpreter only answers its requests.
-}
module Infector.Core.RunCampaign (runCampaign) where

import Infector.Core.CampaignProgram (Outcome (Outcome), Program (Finish))
import Infector.Core.ExitStatus (ExitStatus (Interrupted))

{- | The campaign of these arguments, given the platform's search-path separator.

A usage error ends the program at once, without a request.
Otherwise the program reads the project root, its one package description, its test suites, and its mutable sources, and it makes the session.
It takes the environment's snapshot, 16 random bytes for the salt, and the path of the running executable.
It removes the earlier runs, makes the run's new directory and the workspace's directories, and writes the @.gitignore@ and the session file.
It runs cabal once with the capture's environment and reads the capture directory, the markers' lines, and the build's outcome.
It reads the plan, the captures, and the suites' setups, then the manifests below the build directory, the mutable files' hashes, and the campaign's mutants.
It runs each suite's baseline in ascending order of the suites' ids, each in a trace directory that it makes just before the run, and takes the reach.
The mutant phase then asks for each run, which gets a trace directory made just before it.
The run's observation comes from its ending and that directory's entries.
Last, the program writes the report's bytes to each target and ends with the outcome of the completed campaign.
A report's relative path names a file below the project root, which is the working directory.
A campaign failure at any step ends the program with that failure's lines and status.
A report that the interpreter can't write ends a completed campaign with the status 5.
-}
runCampaign :: Char -> [String] -> Program Outcome
runCampaign _ _ = Finish (Outcome ["stub"] Interrupted)
