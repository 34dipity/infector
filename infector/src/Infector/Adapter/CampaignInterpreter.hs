{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The interpreter of the campaign program, which answers each request with the real file system and real processes.
It decides nothing, since every choice and the order of every step live in the program.
'perform' answers one request, and 'interpret' performs a program's requests in order.

A request's own handling turns the failures that its documentation names into answers.
Any other @IOException@ of any request gives exactly the request's @abortLine@ and never the text of the operating system's error.
Only @WriteProgress@ differs: it drops its lines when standard error can't take them, as the final lines of a run do.
An exception that's no @IOException@ escapes to the caller, so an interruption still reaches it.
A child process whose wait such an exception interrupts ends before the exception goes on.

Every request that waits for a process, and the wait for the project's lock, run under a supervisor.
Each child leads a process group of its own, and cabal a session of its own.
A request that waits notices the supervisor's record of an interrupting signal before it starts and while it waits.
It then ends its child's group and answers with the recorded signal, so every later request that waits answers so before it starts.
Cabal gets @SIGTERM@ first and a grace period to exit.
Other commands get @SIGKILL@ at once.
A guard also ends any group members that outlive their leader.
A request that doesn't wait never looks at the record.

Four requests read the state of the process itself: @CanonicalWorkingDirectory@, @EnvironmentEntries@, @ExecutablePath@, and @RunCabal@.
@CanonicalWorkingDirectory@ gives the canonical path of the process's working directory.
@EnvironmentEntries@ gives the process's environment in the operating system's order, with every repeated name kept.
@ExecutablePath@ gives the canonical absolute path of the running executable, since cabal's arguments must be identical between runs.
@RunCabal@ starts the program @cabal@ that the process's own search path names.
Cabal gets a standard input at its end from the start, and both of its output streams go to the process's standard error.
An exception that interrupts the wait for cabal ends cabal's group first.
The contract suite performs these four only through whole runs of the executable, never inside its own process.
A request that inspects an interface also passes the process's environment to the compiler, with one variable that names the interface.
-}
module Infector.Adapter.CampaignInterpreter (
    perform,
    performWithin,
    interpret,
    interpretProject,
    interpretProjectWithin,
) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread)
import Control.Concurrent.Chan (Chan, newChan, readChan, writeChan)
import Control.Exception (IOException, SomeException, bracket, catch, evaluate, mask, mask_, onException, throwIO, try, tryJust, uninterruptibleMask_)
import Control.Monad (filterM, guard, replicateM_, unless, void, when, (>=>))
import Data.Bits ((.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Either (fromRight)
import Data.Foldable (toList, traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Distribution.InstalledPackageInfo (importDirs, installedUnitId, libraryDirs, parseInstalledPackageInfo)
import Distribution.Types.UnitId (unUnitId)
import Foreign.C.Error (Errno (Errno), eINTR, eLOOP, eNOTDIR, eWOULDBLOCK, getErrno, throwErrno)
import Foreign.C.Types (CInt (CInt))
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Fingerprint (Fingerprint, getFileHash)
import GHC.IO.Exception (IOException (ioe_errno))
import GHC.IO.Handle (hDuplicate)
import Infector.Adapter.GitDiff (changedLines, resolveCommit)
import Infector.Adapter.InterfaceQuery (interfaceCommand)
import Infector.Adapter.PluginBuild (provisionPlugin, readProjectCompiler, registeredPluginLibrary)
import Infector.Adapter.Supervisor (Child, Ending (KilledAtOnce, TerminatedFirst), Interruption (Interruption), Supervisor, awaitChild, capturedText, clockReading, endChild, exitCodeNumber, interruptIfRecorded, newSupervisor, retryUntil, startChild, watchChild)
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CampaignProgram (
    InterfaceEvidence (UnattestedSource, UnknownInterface, UsesManifest),
    Program (Finish, Perform),
    ScheduledRun (ScheduledRun),
    Step (
        AppendDurably,
        AwaitRun,
        CanonicalPath,
        CanonicalWorkingDirectory,
        CapturedBytes,
        DirectoriesIn,
        DirectoryEntries,
        EnvironmentEntries,
        ExecutablePath,
        ExistingRegularFiles,
        InterfaceUsesManifest,
        MakeDirectories,
        MakeNewDirectory,
        MonotonicNanoseconds,
        ProvisionPlugin,
        RandomBytes,
        ReadChangedLines,
        ReadFileBytes,
        ReadInterfaceEvidence,
        ReadProjectCompiler,
        RefreshCabalRegistration,
        RegisteredPluginLibrary,
        RegularFilesBelow,
        RegularFilesIn,
        RegularFilesInSubtrees,
        RemoveRuns,
        RemoveTemporary,
        ResolveGitCommit,
        ResolveReportDestination,
        RunCabal,
        RunSuite,
        RunWithDeadline,
        WriteFileAtomically,
        WriteFileDurably,
        WriteProgress
    ),
    SuiteOutputPaths (suiteStandardError, suiteStandardOutput),
    abortLine,
    temporaryPath,
 )
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Core.Duration (Microseconds, Nanoseconds (Nanoseconds))
import Infector.Core.InterfaceUsage (InterfaceUsage (InterfaceUsage), readInterfaceUsage)
import Infector.Core.Interruption (Waited (Answered, InterruptedBy), waited)
import Infector.Core.Pipeline (outputBytes, projectLockWaitLine)
import Infector.Core.ProcessEnding (ProcessEnding, endingOfCode)
import Infector.Core.SuiteRun (DeadlineRunEnding (RunEndedAs), SuiteRun (runArguments, runEnvironment, runExecutable, runTraceDirectory, runWorkingDirectory), deadlineRunEnding, polledEnding)
import Infector.Protocol.Digest (fingerprintOf, renderDigest)
import System.Directory (canonicalizePath, createDirectory, createDirectoryIfMissing, createDirectoryLink, findExecutable, getCurrentDirectory, listDirectory, makeAbsolute, removeDirectoryRecursive, removeFile, renameFile)
import System.Environment (getEnvironment, getExecutablePath)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (dropExtension, equalFilePath, isRelative, makeRelative, normalise, splitDirectories, takeDirectory, takeFileName, (</>))
import System.IO (Handle, IOMode (ReadMode, WriteMode), hClose, hFlush, stderr, withBinaryFile)
import System.IO.Error (isAlreadyExistsError, isDoesNotExistError)
import System.Posix.Directory (closeDirStream, openDirStream)
import System.Posix.Files (FileStatus, fileSize, getFdStatus, getFileStatus, getSymbolicLinkStatus, isDirectory, isRegularFile)
import System.Posix.IO (FdOption (CloseOnExec), OpenFileFlags (append, cloexec, creat, exclusive, nofollow), OpenMode (ReadOnly, WriteOnly), closeFd, defaultFileFlags, openFd, setFdOption)
import System.Posix.IO.ByteString qualified as ByteStringIO
import System.Posix.Temp (mkdtemp)
import System.Posix.Types (Fd (Fd))
import System.Posix.Unistd (fileSynchronise)
import System.Process (CreateProcess (cwd, env, new_session, std_err, std_in, std_out), StdStream (UseHandle), proc)

{- | The answer to one request, or the request's fixed line when the interpreter can't answer it.
Each request's own handling gives the answers that its documentation names, and one wrapper turns any other @IOException@ into the fixed line.
-}
perform :: forall next. Step next -> IO (Either Text next)
perform step = newSupervisor >>= (`performWithin` step)

{- | The answer to one request as 'perform' gives it, where every request that waits for a process waits under this supervisor.
Such a request answers with the recorded signal when the record held one before the request or got one during the wait.
Its child's group has ended by then.
An @AwaitRun@ request gives its one completion, and its other runs' groups end before the answer.
-}
performWithin :: forall next. Supervisor -> Step next -> IO (Either Text next)
performWithin supervisor step = withWorkers (\workers -> performWith supervisor (inspectInterface supervisor) workers step)

performWith :: forall next. Supervisor -> (FilePath -> FilePath -> IO InterfaceUsage) -> Workers -> Step next -> IO (Either Text next)
performWith supervisor inspect workers step = case step of
    CanonicalWorkingDirectory continue -> answered (continue <$> (canonicalizePath =<< getCurrentDirectory))
    RegularFilesIn directory continue -> answered (continue <$> (filterM (isRegularPath . (directory </>)) =<< listDirectory directory))
    ReadFileBytes path continue -> answered (continue <$> fileBytes path)
    InterfaceUsesManifest compiler path bytes continue -> answered . fmap continue . wait $ do
        absolute <- canonicalizePath path
        evidence <- readInterfaceEvidence inspect compiler (dropExtension (dropExtension absolute)) (Just (absolute, bytes))
        pure (evidence == UsesManifest)
    ReadInterfaceEvidence compiler path manifest continue ->
        Right . continue <$> wait (either (\(_ :: IOException) -> UnknownInterface) id <$> try (readInterfaceEvidence inspect compiler path manifest))
    ExistingRegularFiles directory candidates continue -> answered (continue <$> existingRegularFiles directory candidates)
    ResolveReportDestination path continue -> answered (continue <$> (requireDirectoryByStatus (takeDirectory path) >> canonicalizePath path))
    CanonicalPath path continue -> answered (continue <$> existingCanonicalPath path)
    EnvironmentEntries continue -> answered (continue <$> getEnvironment)
    RandomBytes count continue -> answered (continue <$> randomBytes count)
    ExecutablePath continue -> answered (continue <$> (canonicalizePath =<< getExecutablePath))
    MakeDirectories directories next -> answered (next <$ traverse_ (createDirectoryIfMissing True) directories)
    MakeNewDirectory directory continue -> answered (continue <$> newDirectory directory)
    RemoveRuns directory runs next -> answered (next <$ removeRuns directory runs)
    WriteFileAtomically path bytes continue -> answered (continue <$> writeAtomically path bytes)
    WriteFileDurably path bytes continue -> answered (continue <$> writeDurably path bytes)
    RemoveTemporary path next -> answered (next <$ (requireDirectory (takeDirectory path) >> removeEntry (temporaryPath path)))
    AppendDurably path bytes continue -> answered (continue <$> appendDurably path bytes)
    ProvisionPlugin compiler abi continue -> answered (continue <$> wait (provisionPlugin supervisor compiler abi))
    ReadProjectCompiler root continue -> answered (continue <$> wait (readProjectCompiler supervisor root))
    RegisteredPluginLibrary root compiler location continue -> answered (continue <$> wait (registeredPluginLibrary supervisor root compiler location))
    RunCabal arguments environment directory continue -> answered (continue <$> wait (runCabal supervisor arguments environment directory))
    DirectoryEntries directory continue -> answered (continue <$> listDirectory directory)
    DirectoriesIn directory continue -> answered (continue <$> directoriesIn directory)
    RegularFilesBelow directory continue -> answered (continue <$> regularFilesBelow directory)
    RegularFilesInSubtrees root directories continue -> answered (continue <$> regularFilesInSubtrees root directories)
    RefreshCabalRegistration root compiler unit directory next -> answered (next <$ refreshCabalRegistration root compiler unit directory)
    ResolveGitCommit root reference continue -> answered (continue <$> wait (resolveCommit supervisor root reference))
    ReadChangedLines root commit paths continue -> answered (continue <$> wait (changedLines supervisor root commit paths))
    MonotonicNanoseconds continue -> answered (continue <$> monotonicReading)
    RunSuite run outputs continue -> answered (continue <$> wait (childEnding supervisor (fmap (endingOfCode . exitCodeNumber) . awaitChild supervisor) (startSuite supervisor run outputs)))
    CapturedBytes outputs continue -> answered (continue . sum <$> traverse sizeOrNone [suiteStandardOutput outputs, suiteStandardError outputs])
    RunWithDeadline deadline run outputs continue -> answered (continue <$> wait (runWithDeadline supervisor deadline run outputs))
    AwaitRun runs -> answered (awaitRun supervisor workers runs)
    WriteProgress progress next -> Right next <$ writeProgress progress
  where
    aborted :: Either Text next
    aborted = Left (abortLine step)

    -- The one wrapper of every request that touches the system: an @IOException@ that the request didn't answer gives its fixed line.
    answered :: IO next -> IO (Either Text next)
    answered action = either (\(_ :: IOException) -> aborted) Right <$> try action

    wait :: IO a -> IO (Waited a)
    wait = waiting supervisor

-- | The answer of a request that waits, or the recorded signal when the record held one before the wait or ended it.
waiting :: Supervisor -> IO a -> IO (Waited a)
waiting supervisor action = either (\(Interruption signal) -> InterruptedBy signal) Answered <$> try (interruptIfRecorded supervisor >> action)

-- | Writes the lines to standard error at once, and drops them when standard error can't take them.
writeProgress :: [Text] -> IO ()
writeProgress progress = void (try @IOException (ByteString.hPut stderr (outputBytes progress) >> hFlush stderr))

{- | The program's value after its requests in order, or the fixed line of the first request that the interpreter couldn't answer.
No request runs after that one.
-}
interpret :: Program a -> IO (Either Text a)
interpret program = newSupervisor >>= (`interpretWithin` program)

{- | The program's value as 'interpret' gives it, where every request that waits for a process waits under this supervisor.
An @AwaitRun@ can leave workers running across requests.
The interpreter stops them before returning or propagating an exception.
-}
interpretWithin :: Supervisor -> Program a -> IO (Either Text a)
interpretWithin supervisor program = withWorkers $ \workers -> do
    cache <- newIORef Map.empty
    let inspect :: FilePath -> FilePath -> IO InterfaceUsage
        inspect = cachedInterface (inspectInterface supervisor) cache

        run :: Program b -> IO (Either Text b)
        run current = case current of
            Finish value -> pure (Right value)
            Perform step@(RegisteredPluginLibrary root compiler location continue) -> do
                library <- performWith supervisor inspect workers (RegisteredPluginLibrary root compiler location id)
                case library of
                    Right (Answered (Right path)) | ';' `elem` path -> do
                        -- GHC treats semicolons as field separators and accepts no escape in the library path.
                        result <- try $ bracket (mkdtemp "/tmp/infector-plugin-XXXXXX") removeLinkDirectory $ \temporary -> do
                            let directory = temporary </> "lib"
                            createDirectoryLink (takeDirectory path) directory
                            run (continue (Answered (Right (directory </> takeFileName path))))
                        pure (either (\(_ :: IOException) -> Left (abortLine step)) id result)
                    _ -> either (pure . Left) (run . continue) library
            Perform step -> performWith supervisor inspect workers step >>= either (pure . Left) run
    run program
  where
    {- The rest of the program runs below the link, so a failed removal of its directory ends the program with the request's line.
    Once the record holds a signal, the failure goes unreported instead, since that line would hide the interruption.
    -}
    removeLinkDirectory :: FilePath -> IO ()
    removeLinkDirectory temporary =
        removeDirectoryRecursive temporary `catch` \(failure :: IOException) -> do
            recorded <- try @Interruption (interruptIfRecorded supervisor)
            either (const (pure ())) (const (throwIO failure)) recorded

-- | Serialize campaigns sharing a checkout before Cabal plans or writes its build.
interpretProject :: Program a -> IO (Either Text a)
interpretProject program = do
    supervisor <- newSupervisor
    either Left (waited (const (Left lockFailure)) Right) <$> interpretProjectWithin supervisor program

{- | Runs the program as 'interpretWithin' does while it holds the project's lock, which serializes campaigns that share a checkout before cabal plans or writes its build.
A program that performs no request takes no lock.
While another campaign holds the lock, the interpreter writes the core's line about the wait once and polls the lock as it polls a child.
The record ends that wait as it ends the wait for a child, and the program then performs no request.
-}
interpretProjectWithin :: Supervisor -> Program a -> IO (Either Text (Waited a))
interpretProjectWithin supervisor program = case program of
    Finish value -> pure (Right (Answered value))
    Perform _ -> do
        result <- try $ bracket (openFd "." ReadOnly defaultFileFlags) closeFd $ \descriptor -> do
            setFdOption descriptor CloseOnExec True
            locked <- waiting supervisor (retryUntil supervisor (writeProgress [projectLockWaitLine]) (tryLock descriptor))
            waited (pure . InterruptedBy) (const (Answered <$> interpretWithin supervisor program)) locked
        pure (either (\(_ :: IOException) -> Left lockFailure) (waited (Right . InterruptedBy) (fmap Answered)) result)

-- | The fixed line of a project directory that the interpreter can't lock.
lockFailure :: Text
lockFailure = "infector: can't lock the project directory"

-- | Whether the descriptor took the exclusive lock at once, where a lock that another process holds answers 'False'.
tryLock :: Fd -> IO Bool
tryLock descriptor = do
    status <- flock descriptor (exclusiveLock .|. withoutWaiting)
    if status == 0
        then pure True
        else do
            errno <- getErrno
            if errno == eWOULDBLOCK then pure False else if errno == eINTR then tryLock descriptor else throwErrno "lock project"

foreign import capi unsafe "sys/file.h flock" flock :: Fd -> CInt -> IO CInt
foreign import capi unsafe "sys/file.h value LOCK_EX" exclusiveLock :: CInt
foreign import capi unsafe "sys/file.h value LOCK_NB" withoutWaiting :: CInt

{- | Reuse an inspection within a campaign while the complete interface fingerprint still matches.
An inspection that the record interrupted gives no usage, so the cache never holds one.
-}
cachedInterface :: (FilePath -> FilePath -> IO InterfaceUsage) -> IORef (Map (FilePath, FilePath) (Fingerprint, InterfaceUsage)) -> FilePath -> FilePath -> IO InterfaceUsage
cachedInterface inspect cache compiler interface = do
    before <- try @IOException (getFileHash interface)
    case before of
        Left _ -> inspect compiler interface
        Right fingerprint -> do
            known <- Map.lookup (compiler, interface) <$> readIORef cache
            case known of
                Just (previous, header) | previous == fingerprint -> pure header
                _ -> do
                    header <- inspect compiler interface
                    after <- try @IOException (getFileHash interface)
                    if after == Right fingerprint
                        then header <$ modifyIORef' cache (Map.insert (compiler, interface) (fingerprint, header))
                        else pure (InterfaceUsage Nothing Set.empty)

readInterfaceEvidence :: (FilePath -> FilePath -> IO InterfaceUsage) -> FilePath -> FilePath -> Maybe (FilePath, ByteString) -> IO InterfaceEvidence
readInterfaceEvidence inspect compiler interface witness = do
    expected <- traverse dependency witness
    InterfaceUsage source files <- inspect compiler interface
    pure $ if maybe False (`Set.member` files) expected then UsesManifest else maybe UnknownInterface UnattestedSource source
  where
    dependency (path, bytes) = do
        absolute <- canonicalizePath path
        pure (absolute, fingerprintOf bytes)

-- | A failed compiler or a malformed response gives no evidence.
inspectInterface :: Supervisor -> FilePath -> FilePath -> IO InterfaceUsage
inspectInterface supervisor compiler interface = do
    command <- interfaceCommand compiler interface
    (status, response) <- capturedText supervisor KilledAtOnce command
    evaluate $ case (status, readInterfaceUsage response) of
        (ExitSuccess, Just usage) -> usage
        _ -> InterfaceUsage Nothing Set.empty

{- | The candidates, relative to this directory, that lead to regular files after their symbolic links, each as given.
The directory must exist, so a missing directory or another entry in its place reaches the caller as a failure.
-}
existingRegularFiles :: FilePath -> [FilePath] -> IO (Set FilePath)
existingRegularFiles directory candidates = do
    requireDirectory directory
    Set.fromList <$> filterM (isRegularPath . (directory </>)) candidates

{- | The canonical path of this path, with every symbolic link, @.@, and @..@ resolved, which must lead to an existing entry.
A canonical path alone doesn't show that, so the check of the resolved path's status makes a missing path or a dangling link fail.
-}
existingCanonicalPath :: FilePath -> IO FilePath
existingCanonicalPath path = canonicalizePath path >>= \canonical -> canonical <$ getFileStatus canonical

{- | Read the requested bytes from @\/dev\/urandom@, the operating system's source of randomness.
A negative count fails as the read of a negative count fails.
-}
randomBytes :: Int -> IO ByteString
randomBytes count = withBinaryFile "/dev/urandom" ReadMode (`ByteString.hGet` count)

{- | Removes each run's entry from this runs directory, the entry named by the run id's 16 lowercase hexadecimal digits.
The runs directory must exist, and each named entry goes whatever its kind, where a missing one is no failure.
-}
removeRuns :: FilePath -> [RunId] -> IO ()
removeRuns directory runs = do
    requireDirectory directory
    traverse_ (\(RunId digest) -> removeEntry (directory </> Text.unpack (renderDigest digest))) runs

{- | Removes the entry at this path without following a symbolic link, and a missing entry is no failure.
A directory goes with everything below it, where each symbolic link goes without its target, and any other entry, a link included, goes alone.
-}
removeEntry :: FilePath -> IO ()
removeEntry path = tryJust (guard . isDoesNotExistError) (getSymbolicLinkStatus path) >>= either pure removeOf
  where
    removeOf :: FileStatus -> IO ()
    removeOf entry
        | isDirectory entry = removeDirectoryRecursive path
        | otherwise = removeFile path

{- | The paths of the regular files below this directory at any depth, each as this directory, a @/@, and the path below it.
The named directory resolves like any path, so a link to a directory leads to the link's target, and a path that leads to no directory gives nothing.
Below it, the walk takes each entry's own status, so it lists no link to a file and enters no link to a directory.
A directory below it that the walk can't list reaches the caller as a failure.
-}
regularFilesBelow :: FilePath -> IO [FilePath]
regularFilesBelow directory = tryJust (guard . leadsNowhere) (getFileStatus directory) >>= either (const (pure [])) walkFrom
  where
    walkFrom :: FileStatus -> IO [FilePath]
    walkFrom status
        | isDirectory status = walk directory
        | otherwise = pure []

    walk :: FilePath -> IO [FilePath]
    walk below = listDirectory below >>= fmap concat . traverse (entryFiles . (\name -> below <> "/" <> name))

    entryFiles :: FilePath -> IO [FilePath]
    entryFiles path = filesOf path =<< getSymbolicLinkStatus path

    filesOf :: FilePath -> FileStatus -> IO [FilePath]
    filesOf path entry
        | isRegularFile entry = pure [path]
        | isDirectory entry = walk path
        | otherwise = pure []

-- | Enter each selected directory through real directories below the build root.
regularFilesInSubtrees :: FilePath -> Set FilePath -> IO [FilePath]
regularFilesInSubtrees root directories = concat <$> traverse (\directory -> withinDirectory root directory [] regularFilesBelow) (Set.toAscList directories)

-- | Reach the target through real directories below the root, or return the supplied value when the route is absent.
withinDirectory :: FilePath -> FilePath -> a -> (FilePath -> IO a) -> IO a
withinDirectory root target absent action
    | isRelative relative && equalFilePath (root </> relative) target && ".." `notElem` components = descend root components
    | otherwise = pure absent
  where
    relative = makeRelative (normalise root) (normalise target)
    components = filter (/= ".") (splitDirectories relative)
    descend parent [] = action parent
    descend parent (name : rest) = do
        let child = parent </> name
        directory <- tryJust (guard . leadsNowhere) (isDirectory <$> getSymbolicLinkStatus child)
        if fromRight False directory then descend child rest else pure absent

refreshCabalRegistration :: FilePath -> Text -> UnitId -> FilePath -> IO ()
refreshCabalRegistration root compiler (UnitId unit) directory =
    when (all simpleName [compiler, unit]) $
        withinDirectory root (root </> "build") () $ \build ->
            withinDirectory build (directory </> "cache") () refresh
  where
    simpleName name = not (Text.null name) && name `notElem` [".", ".."] && takeFileName (Text.unpack name) == Text.unpack name
    refresh cache = do
        let marker = cache </> "registration"
        cached <- tryJust (guard . leadsNowhere) (getSymbolicLinkStatus marker)
        when (either (const False) isRegularFile cached) $ do
            bytes <- fileBytes (root </> "packagedb" </> Text.unpack compiler </> Text.unpack unit <> ".conf")
            current <- maybe (pure False) matchesOutput bytes
            unless current (void (tryJust (guard . isDoesNotExistError) (removeFile marker)))
    matchesOutput bytes = case parseInstalledPackageInfo bytes of
        Left _ -> pure False
        Right (_, info) | unUnitId (installedUnitId info) == Text.unpack unit -> do
            let directories = if null (importDirs info) then libraryDirs info else importDirs info
            output <- canonicalizePath (directory </> "build")
            paths <- traverse canonicalizePath directories
            pure (null paths || any (isRelative . makeRelative output) paths)
        Right _ -> pure False

{- | Runs the suite with exactly the run's executable, arguments, working directory, and environment in a process group of its own, and answers the process's ending.
Its two output streams go to the two files, and the interpreter creates or truncates each of them.
An output file that the interpreter can't open is a failure before the process exists, so the suite didn't start.
-}
startSuite :: Supervisor -> SuiteRun -> SuiteOutputPaths -> IO (Maybe Child)
startSuite supervisor run outputs =
    withBinaryFile (suiteStandardOutput outputs) WriteMode $ \output ->
        withBinaryFile (suiteStandardError outputs) WriteMode (fmap Just . startWithStreams supervisor KilledAtOnce suite output)
  where
    suite :: CreateProcess
    suite = (proc (runExecutable run) (runArguments run)){cwd = Just (runWorkingDirectory run), env = Just (Map.toList (runEnvironment run))}

{- | The answer of 'RunWithDeadline': the ending of the suite's run, or nothing when the suite didn't start.
The interpreter opens both output files for reading before the process exists, and it creates a file that a path doesn't name yet.
'startSuite' then truncates those same files, so each descriptor reads the size of a file that the suite writes.
A file that the run removes or replaces thus keeps its place in the sum, as the run keeps its own descriptor.
A file that the interpreter can't open for reading is a failure before the process exists, so the suite didn't start.
Both descriptors close once the run ended, whether by an answer or by an exception, and the first closes when the second open fails.
-}
runWithDeadline :: Supervisor -> Microseconds -> SuiteRun -> SuiteOutputPaths -> IO (Maybe DeadlineRunEnding)
runWithDeadline supervisor deadline run outputs =
    reading (suiteStandardOutput outputs) $ \output -> reading (suiteStandardError outputs) $ \errors ->
        childEnding supervisor (deadlineEnding supervisor deadline output errors) (startSuite supervisor run outputs)
  where
    reading :: FilePath -> (Fd -> IO (Maybe DeadlineRunEnding)) -> IO (Maybe DeadlineRunEnding)
    reading path wait = bracket (try (openFd path ReadOnly defaultFileFlags{creat = Just 0o666, cloexec = True})) (traverse_ closeFd) (either (\(_ :: IOException) -> pure Nothing) wait)

-- | A reading of the system's monotonic clock.
monotonicReading :: IO Nanoseconds
monotonicReading = Nanoseconds . toInteger <$> getMonotonicTimeNSec

{- | The ending of a suite's run with a deadline from the run's start and with descriptors that read its two output files.
Each poll of a run that goes on reads the supervisor's clock and the sizes of both files through those descriptors, and 'polledEnding' decides from them.
A run past its deadline or beyond the output cap ends its group with @SIGKILL@, and the answer names the bound that ended the run.
A size that a poll can't read fails the request, after the group ended.
-}
deadlineEnding :: Supervisor -> Microseconds -> Fd -> Fd -> Child -> IO DeadlineRunEnding
deadlineEnding supervisor deadline output errors child = do
    start <- clockReading supervisor
    let polled :: IO (Maybe DeadlineRunEnding)
        polled = do
            now <- clockReading supervisor
            captured <- sum <$> traverse (fmap (toInteger . fileSize) . getFdStatus) [output, errors]
            traverse (\ending -> RunEndedAs ending <$ endChild supervisor child) (polledEnding deadline (now - start) captured)
    watchChild supervisor child polled (deadlineRunEnding . endingOfCode . exitCodeNumber)

{- | The threads of a scope's outstanding suite runs by trace directory, and the completions that they deliver.
Only the interpreter's thread reads or changes the map, and each worker writes exactly one completion, so no worker needs a lock that the interpreter holds.
A run stays in the map until the interpreter takes its completion, which may wait in the channel meanwhile.
-}
type Workers :: Type
data Workers = Workers (IORef (Map FilePath ThreadId)) (Chan (FilePath, Either SomeException ScheduledAnswer))

-- | The monotonic readings before the start and after the wait, and the answer that 'RunWithDeadline' would give.
type ScheduledAnswer :: Type
type ScheduledAnswer = (Nanoseconds, Nanoseconds, Waited (Maybe DeadlineRunEnding))

{- | Give the action its own workers and stop any that remain when it ends.
Each worker ends its child's group before it delivers its one answer.
Keep the project lock until every worker has answered, even if a second exception arrives during cleanup.
Workers deliver to an unbounded channel without waiting for the interpreter.
-}
withWorkers :: (Workers -> IO a) -> IO a
withWorkers = bracket (Workers <$> newIORef Map.empty <*> newChan) stop
  where
    stop :: Workers -> IO ()
    stop (Workers running completions) = uninterruptibleMask_ $ do
        outstanding <- readIORef running
        traverse_ killThread outstanding
        replicateM_ (Map.size outstanding) (readChan completions)

{- | Starts each new run in a worker of its own and gives the continuation of the first run that completed.
The request must name each run once by its trace directory, and every outstanding run among them, or the request fails before it starts anything.
A worker's exception reaches the caller as the run's failure, so an @IOException@ gives the request's line.
-}
awaitRun :: forall next. Supervisor -> Workers -> NonEmpty (ScheduledRun next) -> IO next
awaitRun supervisor workers@(Workers running completions) runs = do
    outstanding <- readIORef running
    unless (Map.size scheduled == length runs && Map.keysSet outstanding `Set.isSubsetOf` Map.keysSet scheduled) (ioError (userError "the concurrent runs don't match the outstanding runs"))
    traverse_ (startWorker supervisor workers) [run | run <- toList runs, Map.notMember (traceOf run) outstanding]
    (trace, completion) <- mask_ $ do
        delivered@(key, _) <- readChan completions
        modifyIORef' running (Map.delete key)
        pure delivered
    (start, finish, reply) <- either throwIO pure completion
    case Map.lookup trace scheduled of
        Just (ScheduledRun _ _ _ continue) -> pure (continue start finish reply)
        Nothing -> ioError (userError "a completed run isn't among the concurrent runs")
  where
    scheduled :: Map FilePath (ScheduledRun next)
    scheduled = Map.fromList [(traceOf run, run) | run <- toList runs]

    traceOf :: ScheduledRun next -> FilePath
    traceOf (ScheduledRun _ run _ _) = runTraceDirectory run

{- | Starts a worker that runs the suite as 'RunWithDeadline' does, between two monotonic readings, and delivers the result or the exception.
A failed start gets one retry after another check for interruption.
The worker runs unmasked and masks delivery so the interpreter can always collect the answer.
-}
startWorker :: Supervisor -> Workers -> ScheduledRun next -> IO ()
startWorker supervisor (Workers running completions) (ScheduledRun deadline run outputs _) = mask_ $ do
    worker <- forkIOWithUnmask $ \unmask -> do
        answer <- try (unmask measured)
        uninterruptibleMask_ (writeChan completions (runTraceDirectory run, answer))
    modifyIORef' running (Map.insert (runTraceDirectory run) worker)
  where
    measured :: IO ScheduledAnswer
    measured = do
        start <- monotonicReading
        reply <- waiting supervisor (attempt >>= maybe (interruptIfRecorded supervisor >> attempt) (pure . Just))
        finish <- monotonicReading
        pure (start, finish, reply)

    attempt :: IO (Maybe DeadlineRunEnding)
    attempt = runWithDeadline supervisor deadline run outputs

{- | Runs the program @cabal@ that infector's own search path names, with exactly these arguments, this environment, and this working directory, and answers its ending.
A search path without @cabal@ answers that cabal didn't start.
An unset @PATH@ makes the search fail with an IO error, which also answers that cabal didn't start.
A relative or an empty entry of the search path names a file relative to infector's own working directory, so the start takes the found path made absolute.
Both of cabal's output streams get a duplicate of infector's standard error, since the start closes the handles that it gets, and the interpreter relays nothing.
Cabal starts in a session of its own, so the record's signals reach the compilers and linkers that it started together with it.
The group gets @SIGTERM@ so Cabal and GHC can remove unfinished files.
The supervisor requests @SIGKILL@ if the grace period expires.
A guard ends the remaining group members before reaping Cabal, even on a normal exit.
Its writes to a terminal never stop for the terminal's job control.
-}
runCabal :: Supervisor -> [String] -> Map String String -> FilePath -> IO (Maybe ProcessEnding)
runCabal supervisor arguments environment directory = childEnding supervisor (fmap (endingOfCode . exitCodeNumber) . awaitChild supervisor) (findExecutable "cabal" >>= traverse (makeAbsolute >=> start))
  where
    start :: FilePath -> IO Child
    start cabal =
        bracket (hDuplicate stderr) hClose $ \output ->
            bracket (hDuplicate stderr) hClose $
                startWithStreams supervisor TerminatedFirst (proc cabal arguments){cwd = Just directory, env = Just (Map.toList environment), new_session = True} output

{- | The ending of the child process that this action starts, or nothing when the action starts none.
Every failure before the process exists, a start that fails included, answers that the process didn't start.
A missing executable and a missing working directory both make the start fail.
A failure while the interpreter waits for the process reaches the caller, after the child's group ended.
The cleanup also covers an exception between the start and the first poll.
-}
childEnding :: Supervisor -> (Child -> IO ending) -> IO (Maybe Child) -> IO (Maybe ending)
childEnding supervisor wait start = mask $ \restore -> try start >>= either (\(_ :: IOException) -> pure Nothing) (traverse (\child -> restore (wait child) `onException` endChild supervisor child))

{- | Starts a supervised child process with these two handles as its standard output and standard error.
Its standard input is @\/dev\/null@ and immediately reaches end of file.
-}
startWithStreams :: Supervisor -> Ending -> CreateProcess -> Handle -> Handle -> IO Child
startWithStreams supervisor ending child output errors =
    withBinaryFile "/dev/null" ReadMode $ \input ->
        snd <$> startChild supervisor ending child{std_in = UseHandle input, std_out = UseHandle output, std_err = UseHandle errors}

-- | Fails unless the path leads to a directory, since opening a directory's stream fails for a missing path and for any other entry.
requireDirectory :: FilePath -> IO ()
requireDirectory directory = bracket (openDirStream directory) closeDirStream (const (pure ()))

{- | Fails unless the path leads to a directory, by the status of the path alone.
The check needs no read permission for the directory, as the write of a file into it needs none.
-}
requireDirectoryByStatus :: FilePath -> IO ()
requireDirectoryByStatus directory = getFileStatus directory >>= \status -> unless (isDirectory status) (ioError (userError (directory <> " isn't a directory")))

{- | Whether the path leads to a regular file after its symbolic links, a file without read permission included.
A path that leads to no entry leads to no regular file, and any other failure of the check reaches the caller.
-}
isRegularPath :: FilePath -> IO Bool
isRegularPath path = either (const False) isRegularFile <$> tryJust (guard . leadsNowhere) (getFileStatus path)

-- | The bytes of the file at this path by its status, or none when the path leads to no entry.
sizeOrNone :: FilePath -> IO Integer
sizeOrNone path = either (const 0) (toInteger . fileSize) <$> tryJust (guard . leadsNowhere) (getFileStatus path)

{- | Whether a failure says that a path leads to no entry.
That's a missing entry, a dangling symbolic link, a part of the path that's no directory, or a loop of symbolic links.
-}
leadsNowhere :: IOException -> Bool
leadsNowhere failure = isDoesNotExistError failure || (Errno <$> ioe_errno failure) `elem` [Just eNOTDIR, Just eLOOP]

-- | The bytes of the file at this path, or nothing for every failure to read them, a missing path, a dangling link, and a directory included.
fileBytes :: FilePath -> IO (Maybe ByteString)
fileBytes path = either (\(_ :: IOException) -> Nothing) Just <$> try (ByteString.readFile path)

{- | Writes the bytes through the temporary file that 'temporaryPath' names and renames it over the target, as 'replaceThroughTemporary' does, and answers whether that worked.
It first removes a temporary file that an earlier write left, so a write that a signal's default action cut off leaves at most that one file behind.
Every failure answers 'False' and leaves the target unchanged, a target that names a directory included.
-}
writeAtomically :: FilePath -> ByteString -> IO Bool
writeAtomically path bytes =
    either (\(_ :: IOException) -> False) (const True)
        <$> try (removeEntry (temporaryPath path) >> replaceThroughTemporary path bytes (const (pure ())))

{- | Writes the bytes through the temporary file that 'temporaryPath' names with a sync before the rename, as 'replaceThroughTemporary' does, syncs the target's directory, and answers whether every step worked.
It first removes a temporary file that an earlier write left.
The directory opens before the temporary file, so a directory that the process can't open leaves everything unchanged.
A failure before the rename leaves the target unchanged, a target that names a directory included.
A failed sync of the directory after the rename leaves the new bytes in place.
-}
writeDurably :: FilePath -> ByteString -> IO Bool
writeDurably path bytes = either (\(_ :: IOException) -> False) (const True) <$> try write
  where
    write :: IO ()
    write = do
        removeEntry (temporaryPath path)
        bracket (openFd (takeDirectory path) ReadOnly defaultFileFlags{cloexec = True}) closeFd $ \parent -> do
            replaceThroughTemporary path bytes fileSynchronise
            fileSynchronise parent

{- | Creates the temporary file that 'temporaryPath' names anew, writes the bytes, finishes the file with the action, closes it, and renames it over the target.
The creation never follows a symbolic link and gives the permissions of a plain creation under the umask.
A failure before the rename removes the temporary file.
-}
replaceThroughTemporary :: FilePath -> ByteString -> (Fd -> IO ()) -> IO ()
replaceThroughTemporary path bytes finish =
    ( bracket (openFd temporary WriteOnly defaultFileFlags{creat = Just 0o666, exclusive = True, nofollow = True, cloexec = True}) closeFd (\descriptor -> writeAll descriptor bytes >> finish descriptor)
        >> renameFile temporary path
    )
        `onException` removeEntry temporary
  where
    temporary :: FilePath
    temporary = temporaryPath path

{- | Appends the bytes at the file's end through a descriptor opened for appending, syncs the file, and answers whether the append and the sync worked.
A missing file gets created with the permissions of a plain creation under the umask.
The directory then gets synced after the file, so the new entry reaches the storage too.
The directory opens before the creation, so a directory that the process can't open leaves no file behind.
The open never follows a symbolic link at the path, so a link there answers 'False' and changes nothing, and the descriptors close on exec and at the end.
Every failure answers 'False', where a failure in the middle of the write can leave a prefix of the bytes at the file's end.
-}
appendDurably :: FilePath -> ByteString -> IO Bool
appendDurably path bytes = either (\(_ :: IOException) -> False) (const True) <$> try appendSynced
  where
    appendSynced :: IO ()
    appendSynced = do
        existing <- tryJust (guard . isDoesNotExistError) (getSymbolicLinkStatus path)
        case existing of
            Right _ -> appendTo defaultFileFlags
            Left () -> bracket (openFd (takeDirectory path) ReadOnly defaultFileFlags{cloexec = True}) closeFd $ \parent ->
                appendTo defaultFileFlags{creat = Just 0o666} >> fileSynchronise parent

    appendTo :: OpenFileFlags -> IO ()
    appendTo flags = bracket (openFd path WriteOnly flags{append = True, nofollow = True, cloexec = True}) closeFd (\descriptor -> writeAll descriptor bytes >> fileSynchronise descriptor)

-- | Writes every byte through the descriptor, since a write may take fewer bytes than it got, so the rest follows in another write.
writeAll :: Fd -> ByteString -> IO ()
writeAll descriptor remaining = unless (ByteString.null remaining) $ do
    written <- ByteStringIO.fdWrite descriptor remaining
    writeAll descriptor (ByteString.drop (fromIntegral written) remaining)

{- | The names of the entries directly in this directory whose own status is a directory's, so a symbolic link never counts.
An entry that goes away during the listing counts as none, and a directory that the process can't list reaches the caller as a failure.
-}
directoriesIn :: FilePath -> IO [FilePath]
directoriesIn directory = listDirectory directory >>= filterM (\name -> either (const False) isDirectory <$> tryJust (guard . isDoesNotExistError) (getSymbolicLinkStatus (directory </> name)))

-- | Makes this one directory and answers 'True', or answers 'False' and changes nothing when any entry already exists at the path.
newDirectory :: FilePath -> IO Bool
newDirectory directory = either (const False) (const True) <$> tryJust (guard . isAlreadyExistsError) (createDirectory directory)
