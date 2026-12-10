-- | The adapter that discovers targets, runs a gate's tools, and returns the verdict.
module Infector.Policy.Run (runGate, discover, runSuites, runAdvisoryCommand, runReleaseAssetsCommand) where

import Control.Exception (bracket)
import Control.Monad (filterM)
import Data.Aeson (encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (traverse_)
import Data.List (sort)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import GHC.IO.Handle (hDuplicate)
import Infector.Policy.Advisories (
    ScannerInvocation (ScannerInvocation),
    ToolRun (ToolEnded, ToolMissing),
    advisoryReport,
    databaseDirectory,
    databaseVariable,
    freezeConstraints,
    repositoryFreezeFile,
    runAdvisories,
    scannerExecutable,
 )
import Infector.Policy.Gate (
    Check (DecideFile, DecideProject, RunTool, RunToolAndDecide),
    Discovery (Absent, Present),
    Environment (repositoryRoot, toolSearchPath),
    Executable (executableName),
    Gate,
    Invocation (invocationArguments, invocationDirectory, invocationExecutable),
    Outcome (Completed, Unavailable),
    Output (Output),
    ProjectFiles (ProjectFiles),
    ProjectPackage (ProjectPackage),
    ProjectPackages (ProjectPackages),
    Target (targetPath),
    Verdict (Rejected),
    assess,
    assessOutput,
    conclude,
    decide,
    plan,
    toolEnvironment,
 )
import Infector.Policy.GuardedIgnores (guardedAdvisories)
import Infector.Policy.ReleaseAssets (
    AssetFailure (MissingArchive, MissingPackageDescription),
    ReleasePackage,
    ReleaseStep (Description, Resolution, SourceArchives, Unpacking, Validation),
    ReleaseVersion,
    archiveName,
    billName,
    completeBill,
    describeArguments,
    freezeArguments,
    parseReleaseVersion,
    projectFile,
    projectPackageFiles,
    releaseAssetsReport,
    sdistArguments,
    stepOutput,
    unpackArguments,
    validateArguments,
 )
import Infector.Policy.Report (Report)
import Infector.Policy.SuiteRun (BuildEnding (BuildEnded, BuildWithoutCabal), SuitePlan (planBuild, planTests), SuiteRun (SuiteRun), suitePlan)
import Infector.Policy.Suites (SuiteTarget)
import System.Directory (
    canonicalizePath,
    copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    findExecutablesInDirectories,
    listDirectory,
    makeAbsolute,
    pathIsSymbolicLink,
 )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (normalise, takeDirectory, takeExtension, (</>))
import System.IO (IOMode (WriteMode), hClose, stderr, withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (
    CreateProcess (cwd, env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    proc,
    waitForProcess,
    withCreateProcess,
 )

-- | Runs a gate over targets and returns every failure, including a missing tool or target, as a 'Verdict'.
runGate :: Environment -> Gate -> [Target] -> IO Verdict
runGate environment gate targets = do
    discoveries <- traverse (discover environment) targets
    case plan environment gate discoveries of
        Left rejection -> pure (Rejected rejection)
        Right checks -> conclude <$> traverse (runCheck environment) checks

{- | Runs 'runAdvisories' with the list of guarded ignores and the repository's @mise.toml@ and @cabal.project.freeze@, and returns the report of its steps.
A missing @mise.toml@ reads as an empty file, so the pin step fails.
A missing freeze file reads as an empty file too, and the scanner can't read it, so the scan couldn't run and the count doesn't run.
The runner takes the first @osv-scanner@ on the tool search path and runs it in the repository root with standard input at its end.
It gives every run the variable 'databaseVariable', naming the absolute path of 'databaseDirectory' below the repository root.
It keeps the scanner's standard output for the steps and lets its progress on standard error through to the command's standard error.
Every run passes @--offline@, the query of the version included.
-}
runAdvisoryCommand :: Environment -> IO Report
runAdvisoryCommand environment = do
    let root = repositoryRoot environment
    mise <- readOrEmpty (root </> "mise.toml")
    freeze <- readOrEmpty (root </> repositoryFreezeFile)
    database <- makeAbsolute (root </> databaseDirectory)
    found <- findExecutablesInDirectories (toolSearchPath environment) scannerExecutable
    inherited <- getEnvironment
    let variables :: [(String, String)]
        variables = (databaseVariable, database) : filter ((/= databaseVariable) . fst) (toolEnvironment environment inherited)

        runner :: ScannerInvocation -> IO ToolRun
        runner (ScannerInvocation _ arguments) = case found of
            [] -> pure ToolMissing
            program : _ -> do
                scanner <- makeAbsolute program
                uncurry ToolEnded <$> captureStandardOutput (proc scanner arguments){cwd = Just root, env = Just variables}
    advisoryReport <$> runAdvisories guardedAdvisories runner mise freeze

{- | Builds both source archives and a validated bill of materials for each into this directory, and returns the report of the written assets.
Each tool is the first of its name on the tool search path, with the tool environment and @syft@'s check for a newer release turned off.
Each archive unpacks into a temporary directory, whose project resolves it with the pins of the repository's @cabal.project.freeze@.
The first refusal stops the command, and a bill reaches this directory only after its checks and the validator accept it.
-}
runReleaseAssetsCommand :: Environment -> FilePath -> IO Report
runReleaseAssetsCommand environment directory = do
    let root = repositoryRoot environment
    output <- makeAbsolute directory
    freeze <- makeAbsolute (root </> repositoryFreezeFile)
    createDirectoryIfMissing True output
    inherited <- getEnvironment
    version <- parseReleaseVersion <$> readOrEmpty (root </> "version.txt")
    let variables :: [(String, String)]
        variables = (updateCheck, "false") : filter ((/= updateCheck) . fst) (toolEnvironment environment inherited)

        step :: ReleaseStep -> String -> FilePath -> [String] -> IO (Either AssetFailure ByteString)
        step name executable workingDirectory arguments = do
            found <- findExecutablesInDirectories (toolSearchPath environment) executable
            stepOutput name <$> case found of
                [] -> pure ToolMissing
                program : _ -> do
                    absolute <- makeAbsolute program
                    uncurry ToolEnded <$> captureStandardOutput (proc absolute arguments){cwd = Just workingDirectory, env = Just variables}

        describe :: ReleaseVersion -> ReleasePackage -> IO (Either AssetFailure FilePath)
        describe release package = withSystemTempDirectory "infector-release-assets" $ \scratch ->
            step (Unpacking package) "tar" scratch (unpackArguments (output </> archiveName release package) scratch) `andThen` \_ ->
                requireFiles [(scratch </> file, MissingPackageDescription package file) | file <- projectPackageFiles release package] `andThen` \_ -> do
                    ByteString.writeFile (scratch </> "cabal.project") (encodeUtf8 (projectFile freeze release package))
                    step (Resolution package) "cabal" scratch freezeArguments `andThen` \_ -> do
                        let resolved = scratch </> "cabal.project.freeze"
                            described = scratch </> "described.cdx.json"
                            checked = scratch </> billName release package
                            target = output </> billName release package
                        step (Description package) "syft" scratch (describeArguments release package resolved described) `andThen` \_ -> do
                            pins <- freezeConstraints <$> readOrEmpty resolved
                            bill <- completeBill release package pins <$> readOrEmpty described
                            pure bill `andThen` \completed -> do
                                Lazy.writeFile checked (encode completed)
                                step (Validation package) "cyclonedx" scratch (validateArguments checked) `andThen` \_ -> do
                                    copyFile checked target
                                    pure (Right target)

        assets :: ReleaseVersion -> IO (Either AssetFailure [FilePath])
        assets release = do
            let archives = [output </> archiveName release package | package <- [minBound .. maxBound]]
            step SourceArchives "cabal" root (sdistArguments output) `andThen` \_ ->
                requireFiles [(archive, MissingArchive archive) | archive <- archives] `andThen` \_ ->
                    traverseUntilFailure (describe release) [minBound .. maxBound] `andThen` \bills ->
                        pure (Right (archives <> bills))
    releaseAssetsReport <$> (pure version `andThen` assets)
  where
    updateCheck :: String
    updateCheck = "SYFT_CHECK_FOR_APP_UPDATE"

-- | Runs the second action with the result of the first, unless the first refused.
andThen :: IO (Either failure a) -> (a -> IO (Either failure b)) -> IO (Either failure b)
andThen first next = first >>= either (pure . Left) next

-- | Runs the action for each element in order and stops at the first refusal.
traverseUntilFailure :: (a -> IO (Either failure b)) -> [a] -> IO (Either failure [b])
traverseUntilFailure action = foldr (\element rest -> action element `andThen` \result -> fmap (result :) <$> rest) (pure (Right []))

-- | Refuses with the failure of the first path that holds no file.
requireFiles :: [(FilePath, failure)] -> IO (Either failure ())
requireFiles = foldr (\(path, failure) rest -> doesFileExist path >>= \exists -> if exists then rest else pure (Left failure)) (pure (Right ()))

-- | The bytes of a file, or none for a path that holds no file.
readOrEmpty :: FilePath -> IO ByteString
readOrEmpty path = do
    exists <- doesFileExist path
    if exists then ByteString.readFile path else pure ByteString.empty

{- | Runs a process with standard input at its end and returns its status and its standard output, which it collects through a file.
Its standard error gets a duplicate of the command's own, since the start closes the handles that it gets.
-}
captureStandardOutput :: CreateProcess -> IO (ExitCode, ByteString)
captureStandardOutput process = withSystemTempDirectory "infector-policy-scan" $ \directory -> do
    let outputPath = directory </> "stdout"
    exitCode <-
        withBinaryFile outputPath WriteMode $ \outputHandle ->
            bracket (hDuplicate stderr) hClose $ \errors ->
                withCreateProcess
                    process{std_in = CreatePipe, std_out = UseHandle outputHandle, std_err = UseHandle errors}
                    (\input _ _ handle -> traverse_ hClose input >> waitForProcess handle)
    (exitCode,) <$> ByteString.readFile outputPath

{- | Runs the command lines of 'suitePlan' for these suites with the first @cabal@ on the tool search path, in the repository root, and returns how each ended.
Each invocation gets standard input at its end and the command's own standard error for both of cabal's output streams, so the report alone goes to standard output.
The build runs first, a failed build runs no suite, and otherwise every suite runs in the order of the list, also after a failing suite.
A tool search path without @cabal@ runs nothing.
-}
runSuites :: Environment -> [SuiteTarget] -> IO SuiteRun
runSuites environment targets = do
    found <- findExecutablesInDirectories (toolSearchPath environment) "cabal"
    case found of
        [] -> pure (SuiteRun BuildWithoutCabal [(target, Nothing) | target <- targets])
        program : _ -> do
            cabal <- makeAbsolute program
            inherited <- getEnvironment
            let runCabal :: [String] -> IO ExitCode
                runCabal arguments = passThrough (proc cabal arguments){cwd = Just (repositoryRoot environment), env = Just (toolEnvironment environment inherited)}
                plannedRun :: SuitePlan
                plannedRun = suitePlan targets
            built <- runCabal (planBuild plannedRun)
            SuiteRun (BuildEnded built) <$> case built of
                ExitSuccess -> traverse (\(target, arguments) -> (target,) . Just <$> runCabal arguments) (planTests plannedRun)
                ExitFailure _ -> pure [(target, Nothing) | (target, _) <- planTests plannedRun]

{- | Runs a process with standard input at its end and the command's own standard error for both of its output streams, and returns its status.
Each stream gets a duplicate of standard error, since the start closes the handles that it gets.
-}
passThrough :: CreateProcess -> IO ExitCode
passThrough process =
    bracket (hDuplicate stderr) hClose $ \output ->
        bracket (hDuplicate stderr) hClose $ \errors ->
            withCreateProcess
                process{std_in = CreatePipe, std_out = UseHandle output, std_err = UseHandle errors}
                (\input _ _ handle -> traverse_ hClose input >> waitForProcess handle)

-- | Runs one check of a gate and returns its verdict.
runCheck :: Environment -> Check -> IO Verdict
runCheck environment (RunTool invocation) = assess invocation <$> execute environment invocation
runCheck environment (RunToolAndDecide invocation decision) = assessOutput invocation decision <$> execute environment invocation
runCheck environment (DecideFile path decision) = decide path decision <$> ByteString.readFile (repositoryRoot environment </> path)
runCheck environment (DecideProject path importsOf packagesOf decision) = do
    bytes <- ByteString.readFile (repositoryRoot environment </> path)
    projectCanonical <- canonicalizePath (repositoryRoot environment </> path)
    imported <- importedFiles environment importsOf [projectCanonical] (importsOf path bytes)
    let directory = takeDirectory path
        projectPackages directories =
            ProjectPackages directory
                <$> traverse (readPackage environment . normalise . (directory </>)) directories
                <*> descriptionsBelow environment directory
    diagnostic <- either (pure . Just) (fmap decision . projectPackages) (packagesOf (ProjectFiles (path, bytes) imported))
    pure (decide path (const diagnostic) bytes)

{- | Every file that these imports name, directly or through another import, with its bytes or nothing for a file that doesn't exist.
Each file comes once by its canonical path, in the order in which the imports first name it, and the files of the first list count as read already.
A cycle of imports thus ends, also one through a parent directory or a link.
-}
importedFiles :: Environment -> (FilePath -> ByteString -> [FilePath]) -> [FilePath] -> [FilePath] -> IO [(FilePath, Maybe ByteString)]
importedFiles _ _ _ [] = pure []
importedFiles environment importsOf seen (next : rest) = do
    canonical <- canonicalizePath (repositoryRoot environment </> next)
    if canonical `elem` seen
        then importedFiles environment importsOf seen rest
        else do
            exists <- doesFileExist canonical
            contents <- if exists then Just <$> ByteString.readFile canonical else pure Nothing
            later <- importedFiles environment importsOf (canonical : seen) (rest <> foldMap (importsOf next) contents)
            pure ((next, contents) : later)

-- | Every file whose extension is @.cabal@ at any depth below a directory, relative to the repository root unless absolute, in ascending order, without following a linked directory.
descriptionsBelow :: Environment -> FilePath -> IO [FilePath]
descriptionsBelow environment directory = sort . map (normalise . (directory </>)) . filter ((== ".cabal") . takeExtension) <$> filesBelow (repositoryRoot environment </> directory)

{- | The package descriptions directly in a package directory, relative to the repository root unless absolute, in ascending order of their names.
They're the files whose extension is @.cabal@, and a directory that doesn't exist holds none.
-}
readPackage :: Environment -> FilePath -> IO ProjectPackage
readPackage environment directory = do
    let location = repositoryRoot environment </> directory
    exists <- doesDirectoryExist location
    names <- if exists then filterM (doesFileExist . (location </>)) . sort . filter ((== ".cabal") . takeExtension) =<< listDirectory location else pure []
    ProjectPackage directory <$> traverse (\name -> (directory </> name,) <$> ByteString.readFile (location </> name)) names

-- | Lists the files of a target, relative to the repository root unless absolute.
discover :: Environment -> Target -> IO Discovery
discover environment target = do
    let location = repositoryRoot environment </> targetPath target
    isDirectory <- doesDirectoryExist location
    isFile <- doesFileExist location
    case (isDirectory, isFile) of
        (True, _) -> Present target . map (targetPath target </>) <$> filesBelow location
        (False, True) -> pure (Present target [targetPath target])
        (False, False) -> pure (Absent target)

-- | The files below a directory, relative to it and in a stable order, skipping linked directories so that a link cycle can't recur.
filesBelow :: FilePath -> IO [FilePath]
filesBelow directory = do
    entries <- sort <$> listDirectory directory
    concat <$> traverse visit entries
  where
    visit :: FilePath -> IO [FilePath]
    visit entry = do
        let path = directory </> entry
        isDirectory <- doesDirectoryExist path
        isLink <- pathIsSymbolicLink path
        case (isDirectory, isLink) of
            (True, True) -> pure []
            (True, False) -> map (entry </>) <$> filesBelow path
            (False, _) -> pure [entry]

-- | Runs an invocation with the first matching executable on the tool search path, never the process search path.
execute :: Environment -> Invocation -> IO Outcome
execute environment invocation = do
    let executable = invocationExecutable invocation
    found <- findExecutablesInDirectories (toolSearchPath environment) (executableName executable)
    case found of
        [] -> pure (Unavailable executable)
        program : _ -> do
            absoluteProgram <- makeAbsolute program
            inherited <- getEnvironment
            capture
                (proc absoluteProgram (invocationArguments invocation))
                    { cwd = Just (invocationDirectory invocation)
                    , env = Just (toolEnvironment environment inherited)
                    }

-- | Runs a process with standard input at its end and collects both output streams through files, which apply no back-pressure.
capture :: CreateProcess -> IO Outcome
capture process = withSystemTempDirectory "infector-policy-capture" $ \directory -> do
    let outputPath = directory </> "stdout"
        errorPath = directory </> "stderr"
    exitCode <-
        withBinaryFile outputPath WriteMode $ \outputHandle ->
            withBinaryFile errorPath WriteMode $ \errorHandle ->
                withCreateProcess
                    process{std_in = CreatePipe, std_out = UseHandle outputHandle, std_err = UseHandle errorHandle}
                    (\input _ _ handle -> traverse_ hClose input >> waitForProcess handle)
    Completed exitCode <$> (Output <$> readUtf8 outputPath <*> readUtf8 errorPath)

-- | Reads tool output, replacing invalid UTF-8 instead of failing on it.
readUtf8 :: FilePath -> IO Text
readUtf8 path = decodeUtf8Lenient <$> ByteString.readFile path
