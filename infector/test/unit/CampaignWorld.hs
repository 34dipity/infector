{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | A model world that answers the campaign program's requests from its own state.
It holds files, directories, the environment, random bytes, the executable's path, a cabal that acts like cabal, suites that act from a table, and a log of every request.
It answers each request from its arguments and checks what the request assumes at the time of the request.
A request that the world can't answer, such as a read of a path that no scenario put there, fails the test with a message.

The world resolves @.@ and @..@ segments lexically before it follows links, so source directories such as @./src@ and @../shared@ work as on a real file system.

The world is stricter than the interpreter in a few places, and the interpreter answers those requests as their documentation says.
It refuses a read of a path that no scenario prepared, and a write, an append, or a suite's output file below a directory that doesn't exist.
It also refuses the size of an output file that no suite run wrote, which the interpreter counts as none.
A correct program never asks for those, so a program that does has a defect that the tests catch.
It also refuses a symbolic link in the middle of a path, as in a directory made, listed, or checked below a link.
When a link is the last part of a listed or checked directory's path, the world answers an empty list or set instead.
The interpreter answers for the link's target there.
A correct program does ask for such paths when @dist-infector@ is a link, so the scenarios leave that case to the interpreter's contract.
-}
module CampaignWorld (
    Entry (..),
    WorldCabal (..),
    SuiteAct (..),
    World (..),
    Interruption (..),
    Event (..),
    RunView (..),
    interpret,
    interruptAfter,
    requestCount,
    entriesBelow,
    parentOf,
    cabalSpelling,
    interfaceResponse,
    (</>),
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Kind (Type)
import Data.List (intercalate, isPrefixOf, stripPrefix)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.BuildPlan (UnitId)
import Infector.Core.CampaignProgram (
    InterfaceEvidence (UnattestedSource, UnknownInterface, UsesManifest),
    Program (Finish, Perform),
    ProjectCompiler (ProjectCompiler),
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
    SuiteOutputPaths (SuiteOutputPaths, suiteStandardError, suiteStandardOutput),
    temporaryPath,
 )
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Core.CaptureWrapper (CaptureDecision (WriteCapture, WriteFailureMarker), decideCapture, failureMarkerContent)
import Infector.Core.Duration (Microseconds (microsecondsCount), Nanoseconds (Nanoseconds, nanosecondsCount), inNanoseconds)
import Infector.Core.InterfaceUsage (InterfaceUsage (InterfaceUsage), readInterfaceUsage)
import Infector.Core.Interruption (InterruptingSignal, Waited (Answered, InterruptedBy))
import Infector.Core.ProcessEnding (ProcessEnding)
import Infector.Core.SuiteRun (DeadlineRunEnding (RunEndedAs), SuiteRun (runArguments, runEnvironment, runExecutable, runTraceDirectory, runWorkingDirectory), deadlineRunEnding, polledEnding)
import Infector.Core.Toolchain (Toolchain (Toolchain))
import Infector.Protocol.Digest (fingerprintOf, renderDigest)

-- | One entry of the world's file system, by its absolute path.
type Entry :: Type
data Entry
    = RegularFile ByteString
    | -- | A regular file whose bytes no read can give.
      Unreadable
    | Directory
    | -- | A symbolic link to this absolute path.
      SymbolicLink FilePath
    deriving stock (Eq, Show)

-- | The compiler, environment, and build outputs that the world's cabal supplies.
type WorldCabal :: Type
data WorldCabal = WorldCabal
    { cabalEnding :: Maybe ProcessEnding
    -- ^ How cabal ends, which a cabal that didn't start makes without any effect.
    , cabalAbiTag :: Maybe Text
    -- ^ The optional @abi-tag@ that @cabal path@ reports for the compiler.
    , cabalAdded :: (String, String)
    -- ^ The variable that cabal adds for every suite.
    , cabalPrepended :: String
    -- ^ The segment that cabal puts in front of @PATH@.
    , cabalRemoved :: Maybe String
    -- ^ The variable that cabal removes, if any.
    , cabalSuites :: [(FilePath, [String], FilePath)]
    -- ^ Each suite that cabal runs through the wrapper: its executable, its test options, and its package directory.
    , cabalOutputs :: [(FilePath, Entry)]
    -- ^ What cabal leaves below the build directory by the path below it: the plan and the manifests.
    , cabalSession :: ByteString
    -- ^ The bytes that the session file must hold when cabal starts.
    , cabalCaptureExtras :: [(FilePath, Entry)]
    -- ^ What else appears in the capture directory during the build, by name, such as a stray file or another campaign's capture.
    }

-- | What a suite does in one run: the names it leaves in its trace directory and its ending, or nothing when it doesn't start.
type SuiteAct :: Type
data SuiteAct = SuiteAct [FilePath] (Maybe ProcessEnding)
    deriving stock (Eq, Show)

-- | The state of the world.
type World :: Type
data World = World
    { worldRoot :: FilePath
    , worldEntries :: Map FilePath Entry
    , worldEnvironment :: [(String, String)]
    , worldRandom :: [ByteString]
    -- ^ The answers to the requests for random bytes, one after the other.
    , worldClock :: [Integer]
    -- ^ Monotonic clock readings in nanoseconds for scenarios with measured baseline durations.
    , worldElapsed :: Integer
    {- ^ The nanoseconds that the active runs took so far.
    Without a scenario's reading, the clock reads the log's length plus this time.
    -}
    , worldDurations :: Map String Integer
    {- ^ The nanoseconds that an active run with this value of @INFECTOR_ACTIVE@ takes, where a run without an entry takes none.
    A run that takes its deadline or longer times out at its deadline.
    -}
    , worldOutputBytes :: Map FilePath Integer
    {- ^ The bytes that a suite run writes to the output file at this path, where a file without an entry stays empty.
    A run with a deadline that writes more than the cap to its two files together ends at the output limit, unless it reaches its deadline.
    -}
    , worldDeadlines :: [Int]
    -- ^ The active runs' deadlines in microseconds, in reverse order.
    , worldExecutable :: FilePath
    , worldSeparator :: Char
    , worldCabal :: WorldCabal
    , worldSuites :: Map FilePath [(Maybe String, SuiteAct)]
    -- ^ What each suite's executable does, by the value of @INFECTOR_ACTIVE@ in its run's environment.
    , worldUnwritable :: Set FilePath
    -- ^ The paths that a write can't create.
    , worldCapacity :: Map FilePath Int
    {- ^ The bytes that the file at this path can hold, as on a full disk.
    An append past them puts the bytes that still fit and answers false.
    -}
    , worldInterruption :: Maybe Interruption
    -- ^ The signal that the world records during a request that waits, if any.
    , worldWaits :: Int
    -- ^ The number of requests that wait which the world answered so far.
    , worldLog :: [Event]
    -- ^ The requests in reverse order.
    }

{- | A signal that the world records during one request that waits, as the interpreter records the first interrupting signal.
That request and every later one that waits answer that the signal interrupted them, and every other request answers as usual.
-}
type Interruption :: Type
data Interruption = Interruption
    { interruptedWait :: Int
    -- ^ The number of requests that wait before the one that the signal interrupts.
    , interruptingSignal :: InterruptingSignal
    , interruptedAfterActs :: Bool
    {- ^ Whether the interrupted request's work happened before the signal, as when a killed child already wrote everything.
    Otherwise the signal came before the request started, and the request changes nothing.
    A later request that waits never starts.
    -}
    }
    deriving stock (Eq, Show)

-- | A run of a suite as the log shows it.
type RunView :: Type
data RunView = RunView
    { viewExecutable :: FilePath
    , viewArguments :: [String]
    , viewDirectory :: FilePath
    , viewEnvironment :: [(String, String)]
    , viewTrace :: FilePath
    }
    deriving stock (Eq, Show)

-- | One request in the log, with its arguments.
type Event :: Type
data Event
    = AskedWorkingDirectory
    | ListedRegularFiles FilePath
    | ReadBytes FilePath
    | CheckedExisting FilePath [FilePath]
    | ResolvedPath FilePath
    | ReadEnvironment
    | DrewRandom Int
    | AskedExecutable
    | MadeDirectories [FilePath]
    | MadeNewDirectory FilePath Bool
    | RemovedRuns FilePath [FilePath]
    | Wrote FilePath ByteString Bool
    | -- | A write through a synced temporary file and a synced directory.
      WroteDurably FilePath ByteString Bool
    | -- | The removal of the temporary file of a durable write of the file at this path.
      RemovedTemporary FilePath
    | Appended FilePath ByteString Bool
    | RefreshedLibrary FilePath Text UnitId FilePath
    | RanCabal [String] [(String, String)] FilePath
    | ListedEntries FilePath
    | ListedDirectories FilePath
    | Walked FilePath
    | RanSuite RunView FilePath FilePath
    | -- | The trace paths of all outstanding runs when the world delivers a completion.
      AwaitedRuns [FilePath]
    | -- | The lines that the program wrote to standard error at once.
      WroteProgress [Text]
    | -- | A request that waits, by the name of its constructor, which answered that a signal interrupted it.
      InterruptedWait String
    deriving stock (Eq, Show)

{- | Runs the program in the world, and gives its result and the world at its end.
A program that makes more requests than a large bound fails, so a looping program can't hang a test.
-}
interpret :: World -> Program a -> Either String (a, World)
interpret world program = interruptAfter 100000 world program >>= maybe (Left "the program made more requests than the bound") Right . finished
  where
    finished :: (Maybe a, World) -> Maybe (a, World)
    finished (value, after) = (,after) <$> value

{- | Runs the program in the world for at most this many requests, and gives its result when it finished within them, and the world at its stop.
A program stopped there stands for a process that a signal killed after its last answered request, since the world never holds half of a request.
-}
interruptAfter :: Int -> World -> Program a -> Either String (Maybe a, World)
interruptAfter fuel world program = case program of
    Finish value -> Right (Just value, world)
    Perform step
        | fuel <= 0 -> Right (Nothing, world)
        | otherwise -> answer world step >>= \(next, later) -> interruptAfter (fuel - 1) later next

-- | How many requests the program makes in the world before it finishes, within the same bound as 'interpret'.
requestCount :: World -> Program a -> Either String Int
requestCount = count 0
  where
    count :: Int -> World -> Program a -> Either String Int
    count made world program = case program of
        Finish _ -> Right made
        Perform step
            | made >= 100000 -> Left "the program made more requests than the bound"
            | otherwise -> answer world step >>= \(next, later) -> count (made + 1) later next

-- | The answer to one request, from the world's state, and the world after it.
answer :: forall next. World -> Step next -> Either String (next, World)
answer world step = case step of
    CanonicalWorkingDirectory continue -> pure (continue (worldRoot world), logged AskedWorkingDirectory world)
    RegularFilesIn directory continue -> do
        requireDirectory world "list the regular files in" directory
        pure (continue [name | (path, name) <- children world directory, isRegular world path], logged (ListedRegularFiles directory) world)
    InterfaceUsesManifest _ path bytes continue -> waitFor "InterfaceUsesManifest" continue (pure (Map.lookup (resolved world path) (worldEntries world) == Just (RegularFile bytes), world))
    ReadInterfaceEvidence _ interface witness continue -> waitFor "ReadInterfaceEvidence" continue (pure (interfaceEvidence world interface witness, world))
    ReadFileBytes path continue -> case Map.lookup (resolved world path) (worldEntries world) of
        Just (RegularFile bytes) -> pure (continue (Just bytes), logged (ReadBytes path) world)
        Just _ -> pure (continue Nothing, logged (ReadBytes path) world)
        Nothing -> Left ("the program read " <> path <> ", which no scenario put there")
    ExistingRegularFiles directory candidates continue -> do
        requireDirectory world "check the files below" directory
        pure (continue (Set.fromList [candidate | candidate <- candidates, isRegular world (directory </> candidate)]), logged (CheckedExisting directory candidates) world)
    ResolveReportDestination path continue -> do
        requireDirectory world "resolve a report destination in" (parentOf path)
        pure (continue (resolved world path), world)
    CanonicalPath path continue
        | Map.member (resolved world path) (worldEntries world) -> pure (continue (resolved world path), logged (ResolvedPath path) world)
        | otherwise -> Left ("the program resolved " <> path <> ", which doesn't exist")
    EnvironmentEntries continue -> pure (continue (worldEnvironment world), logged ReadEnvironment world)
    RandomBytes count continue -> case worldRandom world of
        -- The world gives the scenario's bytes unchanged, and the log keeps the count that the program asked for.
        bytes : rest -> pure (continue bytes, logged (DrewRandom count) world{worldRandom = rest})
        [] -> Left "the program asked for more random bytes than the scenario holds"
    ExecutablePath continue -> pure (continue (worldExecutable world), logged AskedExecutable world)
    MakeDirectories directories next -> do
        made <- foldl (\state directory -> state >>= (`makeDirectory` directory)) (Right world) directories
        pure (next, logged (MadeDirectories directories) made)
    MakeNewDirectory directory continue -> do
        requireDirectory world "make a directory in" (parentOf directory)
        if Map.member directory (worldEntries world)
            then pure (continue False, logged (MadeNewDirectory directory False) world)
            else pure (continue True, logged (MadeNewDirectory directory True) (insert directory Directory world))
    RemoveRuns directory runs next -> do
        requireDirectory world "remove runs from" directory
        -- Each named entry goes whatever its kind, a symbolic link without its target, and a name without an entry is no failure.
        let names = [Text.unpack (renderDigest digest) | RunId digest <- runs]
        pure (next, logged (RemovedRuns directory names) (foldl (\state name -> removeBelow (directory </> name) state) world names))
    WriteFileAtomically path bytes continue -> do
        requireDirectory world ("write " <> path <> " into") (parentOf path)
        -- The write first removes a temporary file that an earlier write left, and its own goes as well, since a failure removes it and a rename moves it.
        let cleared = removeBelow (temporaryPath path) world
        if Set.member path (worldUnwritable world) || Map.lookup path (worldEntries world) == Just Directory
            then pure (continue False, logged (Wrote path bytes False) cleared)
            else pure (continue True, logged (Wrote path bytes True) (insert path (RegularFile bytes) cleared))
    WriteFileDurably path bytes continue -> do
        requireDirectory world ("write " <> path <> " into") (parentOf path)
        -- The temporary file goes in either case, since a failure removes it and a rename moves it.
        let cleared = removeBelow (temporaryPath path) world
        if Set.member path (worldUnwritable world) || Map.lookup path (worldEntries world) == Just Directory
            then pure (continue False, logged (WroteDurably path bytes False) cleared)
            else pure (continue True, logged (WroteDurably path bytes True) (insert path (RegularFile bytes) cleared))
    RemoveTemporary path next -> do
        requireDirectory world ("remove the temporary file of " <> path <> " from") (parentOf path)
        pure (next, logged (RemovedTemporary path) (removeBelow (temporaryPath path) world))
    AppendDurably path bytes continue -> do
        requireDirectory world ("append to " <> path <> " in") (parentOf path)
        let appendAfter :: ByteString -> (next, World)
            appendAfter earlier = case Map.lookup path (worldCapacity world) of
                -- A full disk takes the bytes that still fit, and the request answers false.
                Just capacity
                    | ByteString.length earlier + ByteString.length bytes > capacity ->
                        (continue False, logged (Appended path bytes False) (insert path (RegularFile (earlier <> ByteString.take (capacity - ByteString.length earlier) bytes)) world))
                _ -> (continue True, logged (Appended path bytes True) (insert path (RegularFile (earlier <> bytes)) world))
        case (Set.member path (worldUnwritable world), Map.lookup path (worldEntries world)) of
            (False, Nothing) -> pure (appendAfter "")
            (False, Just (RegularFile earlier)) -> pure (appendAfter earlier)
            _ -> pure (continue False, logged (Appended path bytes False) world)
    ProvisionPlugin _ _ continue -> waitFor "ProvisionPlugin" continue (Left "the scenario expected an explicit plugin registration")
    -- The world's cabal reports a toolchain that the bundled plugin doesn't serve, so only an explicit plugin gets past it.
    ReadProjectCompiler _ continue -> waitFor "ReadProjectCompiler" continue (pure (Just (ProjectCompiler "/toolchain/ghc" (Toolchain "ghc-9.8.4" "3.18.2.0") (cabalAbiTag (worldCabal world))), world))
    RegisteredPluginLibrary _ _ _ continue -> waitFor "RegisteredPluginLibrary" continue (pure (Right "/toolchain/libHSinfector-plugin.so", world))
    RunCabal arguments environment directory continue -> waitFor "RunCabal" continue $ do
        let event = RanCabal arguments (Map.toList environment) directory
        later <- runCabal world arguments environment directory
        pure (cabalEnding (worldCabal world), logged event later)
    DirectoryEntries directory continue -> do
        -- A missing path or a regular file ends the run, so the world refuses the request.
        requireDirectory world "list the entries of" directory
        pure (continue (map snd (children world directory)), logged (ListedEntries directory) world)
    DirectoriesIn directory continue -> do
        requireDirectory world "list the directories in" directory
        pure (continue [name | (path, name) <- children world directory, Map.lookup path (worldEntries world) == Just Directory], logged (ListedDirectories directory) world)
    RegularFilesBelow directory continue ->
        -- The named directory resolves like any path, and the walk follows no link below it.
        let target = resolved world directory
         in pure
                ( continue [directory <> drop (length target) path | (path, entry) <- Map.toList (worldEntries world), (target <> "/") `isPrefixOf` path, entry == Unreadable || isFile entry]
                , logged (Walked directory) world
                )
    RegularFilesInSubtrees directory outputs continue ->
        answer world (RegularFilesBelow directory (continue . filter (\path -> any (\output -> (output <> "/") `isPrefixOf` path) outputs)))
    RefreshCabalRegistration build compiler identifier directory next -> pure (next, logged (RefreshedLibrary build compiler identifier directory) world)
    ResolveGitCommit _ _ continue -> waitFor "ResolveGitCommit" continue (Left "the scenario supplied no Git revision")
    ReadChangedLines _ _ _ continue -> waitFor "ReadChangedLines" continue (Left "the scenario supplied no Git changes")
    MonotonicNanoseconds continue -> case worldClock world of
        [] -> pure (continue (Nanoseconds (toInteger (length (worldLog world)) + worldElapsed world)), world)
        now : later -> pure (continue (Nanoseconds now), world{worldClock = later})
    RunWithDeadline deadline run outputs continue -> waitFor "RunWithDeadline" continue (timedRun world deadline run outputs)
    AwaitRun (first@(ScheduledRun deadline run outputs continue) :| others) -> do
        let traces = [runTraceDirectory suite | ScheduledRun _ suite _ _ <- first : others]
            observed = logged (AwaitedRuns traces) world
            start = toInteger (length (worldLog world)) + worldElapsed world
        if Set.size (Set.fromList traces) == length traces then Right () else Left "a concurrent request repeated a trace directory"
        let action :: String
            action = if Map.member "INFECTOR_ACTIVE" (runEnvironment run) then "AwaitRun" else "AwaitBaseline"
        (ending, after) <- waitFor action id (timedRun observed deadline run outputs)
        pure (continue (Nanoseconds start) (Nanoseconds (start + worldElapsed after - worldElapsed world)) ending, after)
    WriteProgress written next -> pure (next, logged (WroteProgress written) world)
    RunSuite run outputs continue -> waitFor "RunSuite" continue (runSuite world run outputs)
    CapturedBytes outputs continue -> do
        sizes <- traverse sizeOf [suiteStandardOutput outputs, suiteStandardError outputs]
        pure (continue (sum sizes), world)
  where
    sizeOf :: FilePath -> Either String Integer
    sizeOf path = case Map.lookup path (worldEntries world) of
        Just (RegularFile bytes) -> Right (toInteger (ByteString.length bytes))
        _ -> Left ("the program asked for the size of " <> path <> ", which no suite run wrote")

    {- The answer of a request that waits, given the name of its constructor and its own answer with the world after its work.
    The world's interruption replaces the answer from its request that waits on, and the work stays only when it happened before the signal.
    -}
    waitFor :: String -> (Waited a -> result) -> Either String (a, World) -> Either String (result, World)
    waitFor name continue own = case worldInterruption world of
        Just (Interruption at signal acted)
            | worldWaits world >= at -> do
                before <- if acted && worldWaits world == at then snd <$> own else pure world
                pure (continue (InterruptedBy signal), counted (logged (InterruptedWait name) before))
        _ -> (\(value, later) -> (continue (Answered value), counted later)) <$> own

    counted :: World -> World
    counted later = later{worldWaits = worldWaits world + 1}

-- | Limit a suite run to its deadline and its output cap, as the interpreter's poll does, and advance the model clock by the time it took.
timedRun :: World -> Microseconds -> SuiteRun -> SuiteOutputPaths -> Either String (Maybe DeadlineRunEnding, World)
timedRun world deadline run outputs = do
    let limit = inNanoseconds deadline
        took = Nanoseconds (maybe 0 (\active -> Map.findWithDefault 0 active (worldDurations world)) (Map.lookup "INFECTOR_ACTIVE" (runEnvironment run)))
        written = sum (map (writtenBytes world) [suiteStandardOutput outputs, suiteStandardError outputs])
        ending started = maybe (deadlineRunEnding started) RunEndedAs (polledEnding deadline took written)
    (started, later) <- runSuite world{worldDeadlines = microsecondsCount deadline : worldDeadlines world} run outputs
    pure (fmap ending started, later{worldElapsed = worldElapsed later + nanosecondsCount (min took limit)})

-- | The bytes that a suite run writes to the output file at this path.
writtenBytes :: World -> FilePath -> Integer
writtenBytes world path = Map.findWithDefault 0 path (worldOutputBytes world)

{- | The ending of a run of a suite and the world after it, or nothing when the suite didn't start.
The world checks the run's trace directory, its capture, and the rest of what the run assumes.
-}
runSuite :: World -> SuiteRun -> SuiteOutputPaths -> Either String (Maybe ProcessEnding, World)
runSuite world run SuiteOutputPaths{suiteStandardOutput = standardOutput, suiteStandardError = standardError} = do
    let environment = runEnvironment run
        view = RunView (runExecutable run) (runArguments run) (runWorkingDirectory run) (Map.toList environment) (runTraceDirectory run)
    trace <- maybe (Left "a suite run without INFECTOR_TRACE") Right (Map.lookup "INFECTOR_TRACE" environment)
    if runTraceDirectory run == trace then Right () else Left ("the run's trace directory " <> runTraceDirectory run <> " differs from its INFECTOR_TRACE " <> trace)
    -- The capture recorded each suite's arguments and working directory, so a run must repeat them.
    case [(options, package) | (executable, options, package) <- cabalSuites (worldCabal world), executable == lexical (runExecutable run)] of
        [(options, package)]
            | (options, package) == (runArguments run, runWorkingDirectory run) -> Right ()
            | otherwise -> Left ("the run of " <> runExecutable run <> " has other arguments or another working directory than its capture")
        _ -> Left ("cabal ran no suite with the executable " <> runExecutable run)
    if trace `elem` [viewTrace earlier | RanSuite earlier _ _ <- worldLog world] then Left ("the trace directory " <> trace <> " was one that an earlier suite run used") else Right ()
    requireDirectory world "run a suite with the trace directory" trace
    if null (children world trace) then Right () else Left ("the trace directory " <> trace <> " isn't empty when its suite starts")
    requireDirectory world "put a suite's standard output in" (parentOf standardOutput)
    requireDirectory world "put a suite's standard error in" (parentOf standardError)
    SuiteAct traced ending <-
        maybe
            (Left ("no scenario expects a run of " <> runExecutable run <> " with INFECTOR_ACTIVE " <> show (Map.lookup "INFECTOR_ACTIVE" environment)))
            Right
            (Map.lookup (lexical (runExecutable run)) (worldSuites world) >>= lookup (Map.lookup "INFECTOR_ACTIVE" environment))
    -- A failure before the process exists means that the suite didn't start: a missing working directory, or an output file that the interpreter can't create.
    let started :: Maybe ProcessEnding
        started
            | not (isDirectory world (runWorkingDirectory run)) || any uncreatable [standardOutput, standardError] = Nothing
            | otherwise = ending
        ran =
            if null started
                then world
                else foldl (\state name -> insert (trace </> name) (RegularFile "") state) (foldl (\state path -> insert path (written path) state) world [standardOutput, standardError]) traced
    pure (started, logged (RanSuite view standardOutput standardError) ran)
  where
    written :: FilePath -> Entry
    written path = RegularFile (ByteString.replicate (fromInteger (writtenBytes world path)) 0)

    uncreatable :: FilePath -> Bool
    uncreatable path = Set.member path (worldUnwritable world) || isDirectory world path

{- | The world after its cabal ran with these arguments, this environment, and this working directory.
At the start, the session file named in @-fplugin-opt@ must hold the scenario's session bytes, and the capture directory of @INFECTOR_CAPTURE_DIR@ must exist and be empty.
In a @test@ run, cabal changes the environment and calls the real wrapper's decision for each suite, which a @build@ run never does.
Every run puts cabal's outputs below the build directory of @--builddir@.
It starts each suite spelled as the real cabal spells it: the package's directory, @/./@, and the rest of the executable's path.
The plan keeps the plain @bin-file@, and a suite's run and its acts count by the lexical path, whatever the spelling.
-}
runCabal :: World -> [String] -> Map String String -> FilePath -> Either String World
runCabal world ["test", "all:tests", "--dry-run", option, "--project-dir=."] _ directory
    | let build = directory </> "dist-infector"
    , directory == worldRoot world
    , option == "--builddir=" <> build
    , Just entry <- lookup "cache/plan.json" (cabalOutputs (worldCabal world)) =
        insertWithParents (build </> "cache/plan.json") entry world
runCabal world arguments environment directory = do
    if directory == worldRoot world then Right () else Left ("cabal ran in " <> directory <> " instead of the project root")
    sessionFile <- single "-fplugin-opt" (mapMaybe (Text.stripPrefix "--ghc-option=-fplugin-opt=Infector.Plugin:" . Text.pack) arguments)
    case Map.lookup (Text.unpack sessionFile) (worldEntries world) of
        Just (RegularFile bytes) | bytes == cabalSession cabal -> Right ()
        Just _ -> Left "the session file doesn't hold the session's bytes when cabal starts"
        Nothing -> Left "the session file doesn't exist when cabal starts"
    buildDirectory <- Text.unpack <$> single "--builddir" (mapMaybe (Text.stripPrefix "--builddir=" . Text.pack) arguments)
    captures <- maybe (Left "cabal got no INFECTOR_CAPTURE_DIR") Right (Map.lookup "INFECTOR_CAPTURE_DIR" environment)
    requireDirectory world "capture into" captures
    if null (children world captures) then Right () else Left "the capture directory isn't empty when cabal starts"
    case cabalEnding cabal of
        Nothing -> pure world
        _ -> do
            let (addedName, addedValue) = cabalAdded cabal
                prepended = Map.adjust (\path -> cabalPrepended cabal <> [worldSeparator world] <> path) "PATH" environment
                suiteEnvironment = maybe id Map.delete (cabalRemoved cabal) (Map.insert addedName addedValue prepended)
                decisions = [decideCapture (worldSeparator world) (Map.toList suiteEnvironment) (cabalSpelling package executable : options) package | (executable, options, package) <- cabalSuites cabal]
                captured = foldl (\state (name, entry) -> insert (captures </> name) entry state) world ([(nameOf decision, RegularFile (bytesOf decision)) | take 1 arguments == ["test"], decision <- decisions] <> cabalCaptureExtras cabal)
            foldl (\state (path, entry) -> state >>= \current -> insertWithParents (buildDirectory </> path) entry current) (Right captured) (cabalOutputs cabal)
  where
    cabal :: WorldCabal
    cabal = worldCabal world

    single :: String -> [Text] -> Either String Text
    single what found = case found of
        [one] -> Right one
        _ -> Left ("cabal's arguments hold " <> show (length found) <> " values of " <> what)

    nameOf :: CaptureDecision -> FilePath
    nameOf decision = case decision of
        WriteCapture name _ -> name
        WriteFailureMarker name _ -> name

    bytesOf :: CaptureDecision -> ByteString
    bytesOf decision = case decision of
        WriteCapture _ bytes -> bytes
        WriteFailureMarker _ failure -> failureMarkerContent failure

logged :: Event -> World -> World
logged event world = world{worldLog = event : worldLog world}

insert :: FilePath -> Entry -> World -> World
insert path entry world = world{worldEntries = Map.insert path entry (worldEntries world)}

insertWithParents :: FilePath -> Entry -> World -> Either String World
insertWithParents path entry world = insert path entry <$> makeDirectory world (parentOf path)

-- | The world with this directory and each of its parents, which fails where a parent is no directory.
makeDirectory :: World -> FilePath -> Either String World
makeDirectory world directory
    | directory == "/" || null directory = Right world
    | otherwise = case Map.lookup directory (worldEntries world) of
        Just Directory -> Right world
        Just _ -> Left ("the program made the directory " <> directory <> ", where a file exists")
        Nothing -> insert directory Directory <$> makeDirectory world (parentOf directory)

removeBelow :: FilePath -> World -> World
removeBelow directory world = world{worldEntries = Map.filterWithKey (\path _ -> path /= directory && not ((directory <> "/") `isPrefixOf` path)) (worldEntries world)}

requireDirectory :: World -> String -> FilePath -> Either String ()
requireDirectory world what directory = case Map.lookup (resolved world directory) (worldEntries world) of
    Just Directory -> Right ()
    _ -> Left ("the program tried to " <> what <> " " <> directory <> ", which isn't a directory")

-- | The paths and names of the entries directly in a directory.
children :: World -> FilePath -> [(FilePath, FilePath)]
children world directory = [(path, drop (length directory + 1) path) | path <- Map.keys (worldEntries world), parentOf path == directory]

-- | The paths of every entry below a directory, at any depth.
entriesBelow :: World -> FilePath -> [FilePath]
entriesBelow world directory = [path | path <- Map.keys (worldEntries world), (directory <> "/") `isPrefixOf` path]

{- | The path that a chain of symbolic links leads to, or the path itself.
The world first takes each @.@ segment out and each @..@ segment back lexically, and then it follows the links of the whole path.
A link's target gets the same lexical treatment.
-}
resolved :: World -> FilePath -> FilePath
resolved world = follow (10 :: Int) . lexical
  where
    follow :: Int -> FilePath -> FilePath
    follow budget path = case Map.lookup path (worldEntries world) of
        Just (SymbolicLink target) | budget > 0 -> follow (budget - 1) (lexical target)
        _ -> path

{- | The path without its @.@ segments, with each @..@ segment taking back the segment before it, and without empty segments.
An absolute path stays absolute, and a relative one stays relative.
-}
lexical :: FilePath -> FilePath
lexical path = start <> intercalate "/" (reverse (foldl step [] (segmentsOf path)))
  where
    start :: FilePath
    start = if "/" `isPrefixOf` path then "/" else ""

    step :: [FilePath] -> FilePath -> [FilePath]
    step kept segment
        | segment `elem` ["", "."] = kept
        | segment == ".." = drop 1 kept
        | otherwise = segment : kept

    segmentsOf :: FilePath -> [FilePath]
    segmentsOf remaining = case break (== '/') remaining of
        (segment, []) -> [segment]
        (segment, _ : rest) -> segment : segmentsOf rest

-- | Whether a path is a directory after its symbolic links.
isDirectory :: World -> FilePath -> Bool
isDirectory world path = Map.lookup (resolved world path) (worldEntries world) == Just Directory

-- | Whether a path is a regular file after its symbolic links.
isRegular :: World -> FilePath -> Bool
isRegular world path = maybe False (\entry -> entry == Unreadable || isFile entry) (Map.lookup (resolved world path) (worldEntries world))

isFile :: Entry -> Bool
isFile entry = case entry of
    RegularFile _ -> True
    _ -> False

{- | A suite's executable as the real cabal spells it when it starts the suite in this package's directory.
A path below the package becomes the package's directory, @/./@, and the rest, and any other path keeps its spelling.
-}
cabalSpelling :: FilePath -> FilePath -> FilePath
cabalSpelling package executable = maybe executable (\rest -> package <> "/./" <> rest) (stripPrefix (package <> "/") executable)

-- | The compiler's response for the given source and file dependencies.
interfaceResponse :: Maybe ByteString -> [(FilePath, ByteString)] -> ByteString
interfaceResponse source witnesses = Char8.pack (show (show . fingerprintOf <$> source, [(path, show (fingerprintOf bytes)) | (path, bytes) <- witnesses]))

{- | Only a matching path and fingerprint in one file record supply the witness.
The source digest identifies a module whose compilation lacks the witness.
-}
interfaceEvidence :: World -> FilePath -> Maybe (FilePath, ByteString) -> InterfaceEvidence
interfaceEvidence world interface witness = case Map.lookup (resolved world interface) (worldEntries world) of
    Just (RegularFile response)
        | Just (InterfaceUsage source files) <- readInterfaceUsage (Char8.unpack response) ->
            case witness of
                Just (path, bytes) | Set.member (resolved world path, fingerprintOf bytes) files -> UsesManifest
                _ -> maybe UnknownInterface UnattestedSource source
    _ -> UnknownInterface

-- | The directory that holds a path.
parentOf :: FilePath -> FilePath
parentOf path = case reverse (dropWhile (/= '/') (reverse path)) of
    "/" -> "/"
    "" -> ""
    withSlash -> init withSlash

(</>) :: FilePath -> FilePath -> FilePath
parent </> child = parent <> "/" <> child

infixr 5 </>
