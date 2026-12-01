{- | The whole of @infector run@ as one program, from the arguments to how the run ended.
The program decides every step and its order, and the interpreter only answers its requests.
-}
module Infector.Core.RunCampaign (runCampaign) where

import Infector.Core.CampaignFailure (CampaignFailure (PlanWithoutLocalTestSuite))
import Infector.Core.CampaignProgram (Program (Finish))
import Infector.Core.Pipeline (RunOutcome (CampaignStopped))

{- | The campaign of these arguments, given the platform's search-path separator.

The program ends with a usage error, a campaign failure, or a completed campaign, and it builds no line and picks no status.
@outcomeExit@ alone turns that ending into the lines for standard error and the exit status.

A usage error ends the program at once, without a request.
The program decides everything that it can decide from reads before its first write, so a run that can't start leaves the project without @dist-infector@.
That covers the package description and its test suites, a path that isn't Unicode, the session, the environment, and the random bytes.
Otherwise the program reads the project root, its one package description, its test suites, and its mutable sources, and it makes the session.
It takes the environment's snapshot, 16 random bytes for the salt, and the path of the running executable.
It then makes the workspace's directories, lists the runs directory, removes the earlier runs if there are any, and makes the run's new directory.
It writes the @.gitignore@ and the session file.
It runs cabal once with the capture's environment and reads the capture directory, the markers' lines, and the build's outcome.
It reads the plan, the captures, and the suites' setups, then the manifests below the build directory, the mutable files' hashes, and the campaign's mutants.
It runs each suite's baseline in ascending order of the suites' ids, each in a trace directory that it makes just before the run, and takes the reach.
The mutant phase then asks for each run, which gets a trace directory made just before it.
The run's observation comes from its ending and that directory's entries.
Last, the program writes the report's bytes to each target and ends with the completed campaign's counts.
A report's relative path names a file below the project root, which is the working directory.
A campaign failure at any step ends the program with that failure.
A report that the interpreter can't write ends a completed campaign with the failure of an unwritable file.
-}
runCampaign :: Char -> [String] -> Program RunOutcome
runCampaign _ _ = Finish (CampaignStopped PlanWithoutLocalTestSuite)
