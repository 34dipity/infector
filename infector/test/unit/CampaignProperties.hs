{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Properties of whole campaigns over generated model worlds.
Each world varies the environment, the random bytes, the number of suites, what each baseline traces, and how each suite treats each mutant.
Every property also requires a step that only a campaign makes, so a program that makes no request can't pass it.
-}
module CampaignProperties (campaignProperties) where

import CampaignWorld (
    Entry (Directory, RegularFile, SymbolicLink),
    Event (Appended, AskedExecutable, AskedWorkingDirectory, AwaitedRuns, CheckedExisting, DrewRandom, InterruptedWait, ListedDirectories, ListedEntries, ListedRegularFiles, MadeDirectories, MadeNewDirectory, RanCabal, RanSuite, ReadBytes, ReadEnvironment, RefreshedLibrary, RemovedRuns, RemovedTemporary, ResolvedPath, Walked, Wrote, WroteDurably, WroteProgress),
    Interruption (Interruption),
    RunView (viewArguments, viewDirectory, viewEnvironment, viewExecutable, viewTrace),
    SuiteAct (SuiteAct),
    World (worldEntries, worldEnvironment, worldInterruption, worldLog, worldRandom, worldWaits),
    cabalSpelling,
    interpret,
    interruptAfter,
    requestCount,
    (</>),
 )
import Control.Monad (when)
import Data.Aeson (Key, Object, Value, eitherDecodeStrict, withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.Kind (Type)
import Data.List (isInfixOf, isPrefixOf, nub, sort, sortOn, uncons)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, PropertyT, annotate, assert, classify, cover, evalEither, evalMaybe, failure, forAll, forAllWith, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CampaignProgram (Program (Finish, Perform), Step (AwaitRun), temporaryPath)
import Infector.Core.CaptureProtocol (cabalEnvironment, runIdOf, saltFromBytes, snapshotOf)
import Infector.Core.ExitStatus (ExitStatus (Interrupted))
import Infector.Core.Interruption (signalName)
import Infector.Core.MutantPhase (MutantPhase (MutantDecided, PhaseComplete, RunNext), startMutantPhase)
import Infector.Core.Pipeline (InterruptionPoint (BeforeMutantRuns, DuringMutantRuns), RunOutcome (CampaignCompleted, CampaignInterrupted), outcomeExit)
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith, KilledBy), interruptingSignalOf)
import Infector.Core.Result (MutantStatus (Duplicate, Equivalent, NotReached, Pending), RunEnding (Failed, Passed), RunObservation (RunObservation), Witness (Unwitnessed, Witnessed), summaryCount)
import Infector.Core.RunCampaign (runCampaign)
import Infector.Core.Workspace (JournalLine (JournalEntry), JournalRecord (recordInputs, recordMutant, recordObservation, recordRun, recordSuite), captureDirectory, decodeJournal, journalPath, runDirectory, runsDirectory)
import Infector.Protocol.MutantIdentity (MutantId, renderMutantId)
import LayoutProject (Fixture (fixtureIds), doctestsExecutable, doctestsId, fixture, groupedWorld, projectWorld, root, sessionFile, suiteExecutable, suiteId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

campaignProperties :: TestTree
campaignProperties =
    testGroup
        "campaign properties"
        [ testProperty "writes each report target once with the report's bytes and writes, makes, removes, and runs nothing else outside dist-infector" (withTests 100 (property containment))
        , testProperty "makes one cabal request with exactly the capture's environment of the snapshot and the salt" (withTests 100 (property cabalRequest))
        , testProperty "puts no inherited segment of the snapshot into a write, a path, an argument, or a line of the outcome" (withTests 100 (property noLeak))
        , testProperty "runs the baselines in ascending order of the suites and then exactly the runs that the mutant phase asks for" (withTests 100 (property suiteRuns))
        , testProperty "makes the same requests for the same world and for a world with its environment in another order" (withTests 100 (property determinism))
        , testProperty "--jobs preserves verdicts, reports, and journal observations in both completion orders" (withTests 200 (property parallelAgreement))
        , testProperty "removes exactly the earlier runs and leaves an entry of the runs directory that's no run" (withTests 100 (property earlierRunsRemoved))
        , testProperty "keeps every record's run at any stop of two campaigns after any earlier journal, and ends a third as one that nothing stopped, running only what the journal lacks" (withTests 300 (property stoppedAndRerun))
        , testProperty "ends a campaign that a signal interrupts at any request that waits with the decided statuses and the pending ones, changes nothing after it, and lets the same command end as one that nothing interrupted" (withTests 300 (property (interruptedAndRerun 1)))
        , testProperty "drains interrupted jobs without new starts, preserves the decided statuses, and resumes serially" (withTests 300 (property (interruptedAndRerun 3)))
        ]

-- | A generated world: its suites by id with their executables and acts, the command line, its report targets, and the world itself.
type Generated :: Type
data Generated = Generated
    { generatedSuites :: [(Text, FilePath, [(Maybe String, SuiteAct)])]
    , generatedArguments :: [String]
    , generatedTargets :: [FilePath]
    -- ^ The absolute path of each report target on the command line.
    , generatedEarlier :: [(String, EarlierRun)]
    -- ^ The earlier runs in the runs directory by name, which also holds one entry that's no run when any earlier run exists.
    , generatedWorld :: World
    }

-- | What an earlier run's entry in the runs directory is.
type EarlierRun :: Type
data EarlierRun
    = -- | A directory with a capture directory below it.
      RunDirectory
    | -- | A regular file.
      RunFile
    | -- | A symbolic link to a directory outside the project, which holds a capture directory with a file.
      RunLink
    deriving stock (Bounded, Enum, Eq, Show)

-- | Letters that no other text of the campaign holds, for the values of the snapshot.
inheritedAlphabet :: String
inheritedAlphabet = "\x436\x449\x44E\x44F\x444\x44B"

genWorld :: Fixture -> Gen Generated
genWorld values = do
    let mutants = map (Text.unpack . renderMutantId) (fixtureIds values)
        candidates = [("layout-doctests", doctestsId, doctestsExecutable), ("layout-test", suiteId, suiteExecutable)] :: [(Text, Text, FilePath)]
    chosen <- Gen.element [[candidates !! 1], candidates]
    suites <- traverse (\(name, identifier, executable) -> (name,identifier,executable,) <$> genActs mutants) chosen
    segments <- Gen.list (Range.linear 1 3) (Gen.string (Range.linear 4 8) (Gen.element inheritedAlphabet))
    others <- Gen.list (Range.linear 0 3) ((,) <$> Gen.element ["ALPHA", "BETA", "GAMMA", "LANG"] <*> Gen.string (Range.linear 4 8) (Gen.element inheritedAlphabet))
    salt <- Gen.bytes (Range.singleton 16)
    targets <- take 2 <$> (Gen.shuffle =<< Gen.subsequence [("report.json", root </> "report.json"), ("/work/report.json", "/work/report.json"), ("/work/other.json", "/work/other.json")])
    names <- nub <$> Gen.frequency [(1, pure []), (2, Gen.list (Range.linear 1 3) (Gen.string (Range.singleton 16) (Gen.element ("0123456789abcdef" :: String))))]
    earlier <- traverse (\name -> (name,) <$> Gen.enumBounded) names
    let base = projectWorld values [(name, executable, acts) | (name, _, executable, acts) <- suites]
        environment = Map.toList (Map.fromList (("PATH", foldr1 (\segment rest -> segment <> ":" <> rest) segments) : ("INFECTOR_ACTIVE", "0000000000000000") : others))
    pure
        Generated
            { generatedSuites = [(identifier, executable, acts) | (_, identifier, executable, acts) <- suites]
            , generatedArguments = ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "infector-plugin-0-inplace"] <> concat [["--report", "json=" <> given] | (given, _) <- targets]
            , generatedTargets = map snd targets
            , generatedEarlier = earlier
            , generatedWorld = base{worldEnvironment = environment, worldRandom = [salt], worldEntries = Map.union (workspace earlier) (worldEntries base)}
            }
  where
    genActs :: [String] -> Gen [(Maybe String, SuiteAct)]
    genActs mutants = do
        traced <- Gen.subsequence mutants
        runs <- traverse (\mutant -> (,) (Just mutant) <$> Gen.frequency [(8, Gen.element [SuiteAct [mutant] (Just (ExitedWith 1)), SuiteAct [mutant] (Just (ExitedWith 0)), SuiteAct [] (Just (ExitedWith 0)), SuiteAct [] (Just (ExitedWith 1))]), (1, pure (SuiteAct [mutant] (Just (KilledBy 15))))]) mutants
        pure ((Nothing, SuiteAct traced (Just (ExitedWith 0))) : runs)

-- | A generated world and the program's outcome and world at its end.
generatedCampaign :: PropertyT IO (Fixture, Generated, RunOutcome, World)
generatedCampaign = do
    values <- evalEither fixture
    generated <- forAllWith describe (genWorld values)
    (outcome, world) <- evalEither (interpret (generatedWorld generated) (runCampaign ':' (generatedArguments generated)))
    pure (values, generated, outcome, world)
  where
    describe :: Generated -> String
    describe generated = show [(identifier, acts) | (identifier, _, acts) <- generatedSuites generated] <> " " <> show (worldEnvironment (generatedWorld generated)) <> " " <> show (generatedArguments generated)

-- | Whether a path is the directory or lies below it by whole segments, without a segment @..@ or @.@.
below :: FilePath -> FilePath -> Bool
below directory path = directorySegments `isPrefixOf` pathSegments && all (`notElem` ["..", "."]) pathSegments
  where
    directorySegments :: [Text]
    directorySegments = segmentsOf directory
    pathSegments :: [Text]
    pathSegments = segmentsOf path
    segmentsOf :: FilePath -> [Text]
    segmentsOf = filter (not . Text.null) . Text.splitOn "/" . Text.pack

{- | The report targets come from the command line: none, one, or two of them.
A target is relative or absolute.
Each target gets exactly one write, and every target the same bytes.
The program writes, makes, or removes nothing else outside @dist-infector@.
The suites' output files and cabal's build directory lie below @dist-infector@ as well.
-}
containment :: PropertyT IO ()
containment = do
    (values, generated, _, world) <- generatedCampaign
    let events = reverse (worldLog world)
        reports = generatedTargets generated
        inside = below (root </> "dist-infector")
        written = [(path, bytes) | Wrote path bytes True <- events]
        others =
            concat [paths | MadeDirectories paths <- events]
                <> [path | MadeNewDirectory path _ <- events]
                <> [directory </> name | RemovedRuns directory names <- events, name <- names]
                <> [path | Wrote path _ _ <- events, path `notElem` reports]
                <> concat [[path, temporaryPath path] | WroteDurably path _ _ <- events]
                <> [temporaryPath path | RemovedTemporary path <- events]
                <> [path | Appended path _ _ <- events]
                <> concat [[standardOutput, standardError] | RanSuite _ standardOutput standardError <- events]
                <> [Text.unpack directory | RanCabal cabalArguments _ _ <- events, Just directory <- map (Text.stripPrefix "--builddir=" . Text.pack) cabalArguments]
    cover 20 "two report targets" (length reports == 2)
    cover 20 "a relative report target" ((root </> "report.json") `elem` reports)
    assert (sessionFile values `elem` map fst written)
    [length [() | (path, _) <- written, path == target] | target <- reports] === map (const 1) reports
    length (nub [bytes | (path, bytes) <- written, path `elem` reports]) === min 1 (length reports)
    [path | Wrote path _ _ <- events, path `elem` reports, (path, True) `notElem` [(other, True) | Wrote other _ True <- events]] === []
    annotate (show [target | target <- others, not (inside target)])
    assert (all inside others)

cabalRequest :: PropertyT IO ()
cabalRequest = do
    (_, generated, _, world) <- generatedCampaign
    bytes <- evalMaybe (case worldRandom (generatedWorld generated) of first : _ -> Just first; [] -> Nothing)
    salt <- evalMaybe (saltFromBytes bytes)
    let captures = captureDirectory (runDirectory root (runIdOf salt))
    expected <- evalEither (either (Left . show) Right (cabalEnvironment ':' salt captures (snapshotOf (worldEnvironment (generatedWorld generated)))))
    [environment | RanCabal _ environment _ <- worldLog world] === [Map.toList expected]

{- | No inherited segment of the snapshot reaches a channel that infector persists or prints.
The channels are the bytes of every write, every path of every request, cabal's arguments, and the suites' arguments.
They also hold the lines written while the campaign runs and the lines of the outcome.
The environments of cabal and of the suites stay out, since they hold inherited values in memory by design.
-}
noLeak :: PropertyT IO ()
noLeak = do
    (values, generated, outcome, world) <- generatedCampaign
    let inherited :: [ByteString]
        inherited = [encodeUtf8 (Text.pack segment) | (_, value) <- worldEnvironment (generatedWorld generated), segment <- splitOn value, not (null segment)]
        channels :: [ByteString]
        channels = [bytes | Wrote _ bytes _ <- worldLog world] <> [bytes | WroteDurably _ bytes _ <- worldLog world] <> [bytes | Appended _ bytes _ <- worldLog world] <> map (encodeUtf8 . Text.pack) (concatMap texts (worldLog world)) <> map encodeUtf8 (fst (outcomeExit outcome))
    assert (sessionFile values `elem` [path | Wrote path _ True <- worldLog world])
    annotate (show [channel | channel <- channels, any (`ByteString.isInfixOf` channel) inherited])
    assert (not (any (\channel -> any (`ByteString.isInfixOf` channel) inherited) channels))
  where
    -- Every path and argument of a request, every line written while the campaign runs, and nothing of an environment.
    texts :: Event -> [String]
    texts event = case event of
        AskedWorkingDirectory -> []
        AwaitedRuns traces -> traces
        ListedRegularFiles directory -> [directory]
        ReadBytes path -> [path]
        CheckedExisting directory candidates -> directory : candidates
        ResolvedPath path -> [path]
        ReadEnvironment -> []
        DrewRandom _ -> []
        AskedExecutable -> []
        MadeDirectories paths -> paths
        MadeNewDirectory path _ -> [path]
        RemovedRuns directory names -> directory : names
        Wrote path _ _ -> [path]
        WroteDurably path _ _ -> [path]
        RemovedTemporary path -> [path]
        Appended path _ _ -> [path]
        RanCabal cabalArguments _ directory -> directory : cabalArguments
        RefreshedLibrary build compiler (UnitId identifier) directory -> [build, Text.unpack compiler, Text.unpack identifier, directory]
        ListedEntries directory -> [directory]
        ListedDirectories directory -> [directory]
        Walked directory -> [directory]
        RanSuite view standardOutput standardError -> [viewExecutable view, viewDirectory view, viewTrace view, standardOutput, standardError] <> viewArguments view
        WroteProgress written -> map Text.unpack written
        InterruptedWait _ -> []

    splitOn :: String -> [String]
    splitOn value = case break (== ':') value of
        (segment, []) -> [segment]
        (segment, _ : rest) -> segment : splitOn rest

suiteRuns :: PropertyT IO ()
suiteRuns = do
    (values, generated, _, world) <- generatedCampaign
    let suites = generatedSuites generated
        suiteOf :: FilePath -> Text
        suiteOf executable = case [identifier | (identifier, other, _) <- suites, cabalSpelling root other == executable] of
            identifier : _ -> identifier
            [] -> "unknown"
        runs = [(suiteOf (viewExecutable view), lookup "INFECTOR_ACTIVE" (viewEnvironment view)) | RanSuite view _ _ <- reverse (worldLog world)]
        baselines = [(identifier, Nothing) | (identifier, _, _) <- suites] :: [(Text, Maybe String)]
        actOf :: Text -> Maybe String -> Maybe SuiteAct
        actOf identifier active = lookup active (concat [acts | (other, _, acts) <- suites, other == identifier])
        reach :: Map MutantId (Set Text)
        reach = Map.fromList [(mutant, Set.fromList [identifier | (identifier, _, _) <- suites, Just (SuiteAct traced _) <- [actOf identifier Nothing], Text.unpack (renderMutantId mutant) `elem` traced]) | mutant <- fixtureIds values]
        oracle :: MutantId -> Text -> RunObservation
        oracle mutant identifier = case actOf identifier (Just (Text.unpack (renderMutantId mutant))) of
            Just (SuiteAct traced ending) -> RunObservation (if ending == Just (ExitedWith 0) then Passed else Failed) (if Text.unpack (renderMutantId mutant) `elem` traced then Witnessed else Unwitnessed)
            Nothing -> RunObservation Failed Unwitnessed
    cover 10 "a mutant runs in two suites" (any ((> 1) . Set.size) (Map.elems reach) && length suites > 1)
    expectedRuns <- evalEither (drive 100 oracle (startMutantPhase (Map.map (Map.fromSet id) reach)))
    runs === baselines <> baselines <> [(identifier, Just (Text.unpack (renderMutantId mutant))) | (mutant, identifier) <- expectedRuns]
  where
    drive :: Int -> (MutantId -> Text -> RunObservation) -> MutantPhase Text -> Either String [(MutantId, Text)]
    drive budget oracle step = case step of
        PhaseComplete _ -> Right []
        MutantDecided _ _ next -> drive budget oracle next
        RunNext mutant identifier _ continue
            | budget <= 0 -> Left "the phase asked for more runs than its budget"
            | otherwise -> ((mutant, identifier) :) <$> drive (budget - 1) oracle (continue (oracle mutant identifier))

-- | The workspace of earlier campaigns: each earlier run's entry of its kind, and a note that's no run, or nothing without an earlier run.
workspace :: [(String, EarlierRun)] -> Map FilePath Entry
workspace earlier
    | null earlier = Map.empty
    | otherwise =
        Map.fromList $
            [(root </> "dist-infector", Directory), (root </> "dist-infector/infector", Directory), (runs, Directory), (runs </> "notes", RegularFile "notes\n"), (keptRuns, Directory)]
                <> concatMap entriesOf earlier
  where
    runs :: FilePath
    runs = runsDirectory root

    entriesOf :: (String, EarlierRun) -> [(FilePath, Entry)]
    entriesOf (name, kind) = case kind of
        RunDirectory -> [(runs </> name, Directory), (runs </> name </> "captures", Directory)]
        RunFile -> [(runs </> name, RegularFile "run\n")]
        RunLink -> (runs </> name, SymbolicLink (keptRuns </> name)) : linkTarget name

-- | The directory outside the project that holds the targets of the earlier runs that are symbolic links.
keptRuns :: FilePath
keptRuns = "/work/kept"

-- | The entries below the target of an earlier run that's a symbolic link with this name.
linkTarget :: String -> [(FilePath, Entry)]
linkTarget name = [(keptRuns </> name, Directory), (keptRuns </> name </> "captures", Directory), (keptRuns </> name </> "captures/kept.json", RegularFile "{}")]

{- | The program removes exactly the earlier runs, in ascending order, and leaves the entry that's no run.
No entry of an earlier run stays, whatever its kind, and the target of an earlier run that's a symbolic link stays whole.
-}
earlierRunsRemoved :: PropertyT IO ()
earlierRunsRemoved = do
    (values, generated, _, world) <- generatedCampaign
    let earlier = sort (map fst (generatedEarlier generated))
        kinds = map snd (generatedEarlier generated)
    cover 30 "earlier runs exist" (not (null earlier))
    cover 10 "an earlier run is a regular file" (RunFile `elem` kinds)
    cover 10 "an earlier run is a symbolic link" (RunLink `elem` kinds)
    assert (sessionFile values `elem` [path | Wrote path _ True <- worldLog world])
    [names | RemovedRuns _ names <- worldLog world] === [earlier | not (null earlier)]
    [path | name <- earlier, path <- Map.keys (worldEntries world), path == runsDirectory root </> name || (runsDirectory root </> name <> "/") `isPrefixOf` path] === []
    [(path, Map.lookup path (worldEntries world)) | (name, RunLink) <- generatedEarlier generated, (path, _) <- linkTarget name]
        === [(path, Just entry) | (name, RunLink) <- generatedEarlier generated, (path, entry) <- linkTarget name]
    [Map.lookup (runsDirectory root </> "notes") (worldEntries world) | not (null earlier)] === [Just (RegularFile "notes\n") | not (null earlier)]

-- | The journal that the world holds before the first stopped campaign.
type PriorJournal :: Type
data PriorJournal
    = NoJournal
    | -- | The journal of a campaign of the same project that nothing stopped.
      SameInputs
    | -- | The journal of a campaign under another infector executable that nothing stopped.
      OtherInputs
    | -- | The journal of a campaign under another infector executable that a signal stopped after any of its requests.
      StoppedOtherInputs
    deriving stock (Bounded, Enum, Eq, Show)

{- | Three campaigns, each with other random bytes.
The first stops after any number of its requests, as a signal would stop the process, the second does the same, and nothing stops the third.
Before the first, the world may hold a journal of an earlier campaign with the same inputs or with others.
It may also hold a temporary file that an earlier write of the journal left.
At each stop, every record names a run whose entry is a directory.
The first stopped campaign drops a record of the earlier journal only after it ran every run that it would run without a stop.
The third campaign ends as the campaign that nothing stopped from the generated world without a journal.
It has the same lines up to the runs' directories, the same status, the same reports, and records of the same observations, each with its own inputs.
It runs exactly the runs of mutants that the stopped campaigns left without a record of its inputs, in their order.
Every output file that its lines name exists, and no temporary file of the journal stays.
-}
stoppedAndRerun :: PropertyT IO ()
stoppedAndRerun = do
    (_, generated, outcome, world) <- generatedCampaign
    prior <- forAll Gen.enumBounded
    stale <- forAll Gen.bool
    let original = generatedWorld generated
        program = runCampaign ':' (generatedArguments generated)
        tool :: FilePath
        tool = "/work/bin/infector"
        withTool entry after = after{worldEntries = Map.alter (const entry) tool (worldEntries after)}
        next bytes after = after{worldLog = [], worldRandom = [bytes]}
        temporary = temporaryPath (journalPath root)
        withStale after = after{worldEntries = Map.union (Map.fromList [(root </> "dist-infector", Directory), (root </> "dist-infector/infector", Directory), (temporary, RegularFile "{\"format\":1")]) (worldEntries after)}
    salt <- evalMaybe (listToMaybe (worldRandom original))
    let priorSalt = ByteString.map (+ 1) salt
        firstSalt = ByteString.map (+ 2) salt
        secondSalt = ByteString.map (+ 3) salt
        thirdSalt = ByteString.map (+ 4) salt
    runs <- traverse (fmap (runDirectory root . runIdOf) . evalMaybe . saltFromBytes) [salt, priorSalt, firstSalt, secondSalt, thirdSalt]
    let toolEntry = Map.lookup tool (worldEntries original)
        otherTool = withTool (Just (RegularFile "another infector\n")) (next priorSalt original)
    earlier <- case prior of
        NoJournal -> pure original
        SameInputs -> snd <$> evalEither (interpret (next priorSalt original) program)
        OtherInputs -> withTool toolEntry . snd <$> evalEither (interpret otherTool program)
        StoppedOtherInputs -> do
            priorTotal <- evalEither (requestCount otherTool program)
            priorStop <- forAll (Gen.int (Range.constant 0 priorTotal))
            withTool toolEntry . snd <$> evalEither (interruptAfter priorStop otherTool program)
    let start = (if stale then withStale else id) (next firstSalt earlier)
        previous = journalOf start
    firstTotal <- evalEither (requestCount start program)
    firstStop <- forAll (Gen.int (Range.constant 0 firstTotal))
    (_, firstHalted) <- evalEither (interruptAfter firstStop start program)
    (_, firstWhole) <- evalEither (interpret start program)
    secondTotal <- evalEither (requestCount (next secondSalt firstHalted) program)
    secondStop <- forAll (Gen.int (Range.constant 0 secondTotal))
    (_, secondHalted) <- evalEither (interruptAfter secondStop (next secondSalt firstHalted) program)
    let inputs = map recordInputs (journalOf world)
        journaled = Set.fromList [(recordSuite record, Text.unpack (renderMutantId (recordMutant record))) | record <- journalOf secondHalted, recordInputs record `elem` inputs]
        dropped = [record | record <- previous, record `notElem` journalOf firstHalted]
    cover 10 "the first stopped campaign journaled a run" (not (null [() | Appended _ _ True <- worldLog firstHalted]))
    cover 10 "the second stopped campaign journaled a run" (not (null [() | Appended _ _ True <- worldLog secondHalted]))
    cover 10 "an earlier journal of other inputs" (prior `elem` [OtherInputs, StoppedOtherInputs] && not (null previous))
    classify "the first stopped campaign dropped an earlier record" (not (null dropped))
    classify "the stopped campaigns journaled every run" (not (Set.null journaled) && Set.fromList (mutantRuns world) == journaled)
    [(stop, missingRuns after) | (stop, after) <- [(firstStop, firstHalted), (secondStop, secondHalted)]] === [(firstStop, []), (secondStop, [])]
    if null dropped then pure () else mutantRuns firstHalted === mutantRuns firstWhole
    (again, rerun) <- evalEither (interpret (next thirdSalt secondHalted) program)
    let normalized = foldr (\run -> map (Text.replace (Text.pack run) (Text.pack (headOr "" runs)))) (fst (outcomeExit again)) (drop 1 runs)
    normalized === fst (outcomeExit outcome)
    snd (outcomeExit again) === snd (outcomeExit outcome)
    [Map.lookup target (worldEntries rerun) | target <- generatedTargets generated] === [Map.lookup target (worldEntries world) | target <- generatedTargets generated]
    mutantRuns rerun === [run | run <- mutantRuns world, Set.notMember run journaled]
    [path | line <- fst (outcomeExit again), Just path <- map (`Text.stripPrefix` line) ["Test stdout: ", "Test stderr: "], Map.notMember (Text.unpack path) (worldEntries rerun)] === []
    observations rerun === observations world
    [recordInputs record | record <- journalOf rerun, recordInputs record `notElem` inputs] === []
    (missingRuns rerun, Map.lookup temporary (worldEntries rerun)) === ([], Nothing)
  where
    headOr :: a -> [a] -> a
    headOr fallback values = maybe fallback fst (uncons values)

    -- The runs that a record of the journal names and whose entries aren't directories.
    missingRuns :: World -> [FilePath]
    missingRuns after = [run | record <- journalOf after, let run = runDirectory root (recordRun record), Map.lookup run (worldEntries after) /= Just Directory]

observations :: World -> [((MutantId, Text), RunObservation)]
observations after = sortOn fst [((recordMutant record, recordSuite record), recordObservation record) | record <- journalOf after]

mutantRuns :: World -> [(Text, String)]
mutantRuns after = [(suiteOf (viewExecutable view), active) | RanSuite view _ _ <- reverse (worldLog after), Just active <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]]
  where
    suiteOf :: FilePath -> Text
    suiteOf executable = if executable == cabalSpelling root doctestsExecutable then doctestsId else suiteId

journalOf :: World -> [JournalRecord]
journalOf after = case Map.lookup (journalPath root) (worldEntries after) of
    Just (RegularFile bytes) -> [record | JournalEntry record <- decodeJournal bytes]
    _ -> []

withOptionalGrouping :: PropertyT IO (Fixture, Bool, Generated)
withOptionalGrouping = do
    (values, ungrouped, _, _) <- generatedCampaign
    grouping <- forAll Gen.bool
    let generated
            | grouping = ungrouped{generatedArguments = generatedArguments ungrouped <> ["--group-duplicates"], generatedWorld = groupedWorld values (generatedWorld ungrouped)}
            | otherwise = ungrouped
    pure (values, grouping, generated)

-- | Let the interpreter deliver the first or the last outstanding result at every step.
parallelAgreement :: PropertyT IO ()
parallelAgreement = do
    (_, _, generated) <- withOptionalGrouping
    limit <- forAll (Gen.int (Range.constant 2 4))
    let start = generatedWorld generated
        arguments = generatedArguments generated
        concurrent = runCampaign ':' (arguments <> ["--jobs", show limit])
        reports after = [Map.lookup target (worldEntries after) | target <- generatedTargets generated]
    (expected, serial) <- evalEither (interpret start (runCampaign ':' arguments))
    (first, earlier) <- evalEither (interpret start concurrent)
    (lastResult, later) <- evalEither (interpret start (lastFirst concurrent))
    let batches = [traces | AwaitedRuns traces <- worldLog earlier <> worldLog later]
    cover 10 "two mutants overlap" (any ((> 1) . length . filter (isInfixOf "/mutants/")) batches)
    assert (all ((<= limit) . length) batches)
    for_ [(first, earlier), (lastResult, later)] $ \(outcome, after) -> do
        outcome === expected
        reports after === reports serial
        sort (mutantRuns after) === sort (mutantRuns serial)
        observations after === observations serial
  where
    lastFirst :: Program a -> Program a
    lastFirst (Finish result) = Finish result
    lastFirst (Perform (AwaitRun runs)) = Perform (AwaitRun (fmap (fmap lastFirst) (NonEmpty.reverse runs)))
    lastFirst (Perform step) = Perform (fmap lastFirst step)

{- | A campaign, with or without @--group-duplicates@, that a signal interrupts at any request that waits, after that request's work or before the request started.
It ends by the signal and asks only for outstanding answers after the interrupted wait.
It starts no process and appends, compacts, and removes nothing after the interruption.
It appends a record for each run of a mutant that ended before the signal and for no other run, a run that an interrupting signal ended included.
Every record names a run whose entry is a directory.
An interruption before the first mutant run gives one line and writes no report.
An interruption among the mutant runs writes each report target, where each mutant is @pending@ or has the status that the campaign that nothing interrupted gives it.
The pending mutants are those left of the mutants to measure, which are as many as the campaign that nothing interrupted measures, its duplicates included.
A serial campaign then ends as the campaign that nothing interrupted, with the same lines up to the runs' directories, the same status, and the same reports.
-}
interruptedAndRerun :: Int -> PropertyT IO ()
interruptedAndRerun jobs = do
    (values, grouping, generated) <- withOptionalGrouping
    let original = generatedWorld generated
        serial = runCampaign ':' (generatedArguments generated)
        program = if jobs == 1 then serial else runCampaign ':' (generatedArguments generated <> ["--jobs", show jobs])
        targets = generatedTargets generated
        next bytes state = state{worldLog = [], worldRandom = [bytes], worldInterruption = Nothing, worldWaits = 0}
    (outcome, world) <- evalEither (interpret original serial)
    uninterrupted <- case outcome of
        CampaignCompleted summary _ -> pure summary
        _ -> annotate "the campaign that nothing interrupted didn't complete" >> failure
    cover 2 "the campaign that nothing interrupted has a duplicate" (summaryCount Duplicate uninterrupted > 0)
    let signalEnded :: Set (Text, String)
        signalEnded = Set.fromList [(identifier, mutant) | (identifier, _, acts) <- generatedSuites generated, (Just mutant, SuiteAct _ (Just ending)) <- acts, isJust (interruptingSignalOf ending)]
        suiteOf :: FilePath -> Text
        suiteOf executable = if executable == cabalSpelling root doctestsExecutable then doctestsId else suiteId
    salt <- evalMaybe (listToMaybe (worldRandom original))
    let secondSalt = ByteString.map (+ 1) salt
        thirdSalt = ByteString.map (+ 2) salt
    runs <- traverse (fmap (runDirectory root . runIdOf) . evalMaybe . saltFromBytes) [salt, secondSalt, thirdSalt]
    -- Two campaigns that a signal interrupts, where the second takes the journal of the first.
    let interruptedCampaign :: World -> PropertyT IO (World, [[(Text, Text)]])
        interruptedCampaign start = do
            (_, whole) <- evalEither (interpret start program)
            let latest = max 0 (worldWaits whole - 1)
                anywhere :: Gen Int
                anywhere = Gen.int (Range.constant 0 latest)
            at <- forAll (if jobs > 1 then Gen.frequency [(3, anywhere), (1, pure latest)] else anywhere)
            signal <- forAll Gen.enumBounded
            acted <- forAll Gen.bool
            (cut, halted) <- evalEither (interpret start{worldInterruption = Just (Interruption at signal acted)} program)
            let events = reverse (worldLog halted)
                (before, after) = break isInterruptedWait events
                isInterruptedWait event = case event of InterruptedWait _ -> True; _ -> False
                interrupted = [name | InterruptedWait name <- events]
                runsBefore = [(suiteOf (viewExecutable view), active) | RanSuite view _ _ <- before, Just active <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]]
                duringRun = any (\name -> name == "RunWithDeadline" || name == "AwaitRun") interrupted
                cutRun = duringRun && acted
                ended = if cutRun then take (length runsBefore - 1) runsBefore else runsBefore
            assert (not (null interrupted) && length interrupted <= jobs)
            nub interrupted === take 1 interrupted
            [event | event <- drop 1 after, changes event] === []
            snd (outcomeExit cut) === Interrupted signal
            length [() | Appended _ _ True <- events] === length (filter (`Set.notMember` signalEnded) ended)
            classify "a run that an interrupting signal ended came before the signal" (any (`Set.member` signalEnded) ended)
            missingRuns halted === []
            classify "the signal came among the mutant runs" duringRun
            when (jobs > 1) (cover 5 "more than one run stopped" (length interrupted > 1))
            classify "the signal came after the request's work" acted
            reports <- case cut of
                CampaignInterrupted _ BeforeMutantRuns -> do
                    assert (not duringRun)
                    fst (outcomeExit cut) === ["infector: interrupted by " <> signalName signal <> " before the first mutant ran"]
                    [path | Wrote path _ _ <- events, path `elem` targets] === []
                    pure []
                CampaignInterrupted _ (DuringMutantRuns _ summary measured) -> do
                    assert duringRun
                    measured === sum [summaryCount status uninterrupted | status <- [minBound .. maxBound], status `notElem` [NotReached, Equivalent, Pending]]
                    assert (summaryCount Pending summary > 0)
                    reportStatuses <- traverse (\target -> evalEither . statusesIn =<< evalMaybe (fileBytes halted target)) targets
                    completeStatuses <- traverse (\target -> evalEither . statusesIn =<< evalMaybe (fileBytes world target)) targets
                    for_ (zip reportStatuses completeStatuses) $ \(statuses, complete) -> do
                        map fst statuses === map fst complete
                        [(identifier, status) | (identifier, status) <- statuses, status /= "pending"] === [(identifier, status) | ((identifier, status), (_, cutStatus)) <- zip complete statuses, cutStatus /= "pending"]
                        [identifier | ((identifier, "not-reached"), (_, cutStatus)) <- zip complete statuses, cutStatus /= "not-reached"] === []
                        length (filter ((== "pending") . snd) statuses) === summaryCount Pending summary
                    classify "a pending mutant ran in a suite before the signal" (any (any (\(identifier, status) -> status == "pending" && Text.unpack identifier `elem` [active | RanSuite view _ _ <- before, Just active <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]])) reportStatuses)
                    pure reportStatuses
                _ -> annotate "the interrupted campaign didn't end by its signal" >> failure
            pure (halted, reports)
    (firstHalted, firstReports) <- interruptedCampaign original
    (secondHalted, secondReports) <- interruptedCampaign (next secondSalt firstHalted)
    {- The second campaign takes the first one's records, so every status that the first decided stays decided.
    A run that an interrupting signal ended leaves no record, so its mutant may be pending again, and so may the duplicate of such a mutant.
    -}
    let decidedIn :: [[(Text, Text)]] -> Set Text
        decidedIn reports = Set.fromList [identifier | statuses <- reports, (identifier, status) <- statuses, status /= "pending"]
        unrecorded = Set.map (Text.pack . snd) signalEnded
        withoutRecords = case map renderMutantId (sort (fixtureIds values)) of
            left : right : _ | grouping && Set.member left unrecorded -> Set.insert right unrecorded
            _ -> unrecorded
        firstDecided = decidedIn firstReports `Set.difference` withoutRecords
    cover 2 "the journal decides a mutant that the second campaign reports" (not (null secondReports) && not (Set.null firstDecided))
    if null firstReports || null secondReports then pure () else assert (firstDecided `Set.isSubsetOf` decidedIn secondReports)
    (again, rerun) <- evalEither (interpret (next thirdSalt secondHalted) serial)
    let normalized = foldr (\run -> map (Text.replace (Text.pack run) (Text.pack (headOr "" runs)))) (fst (outcomeExit again)) (drop 1 runs)
    normalized === fst (outcomeExit outcome)
    snd (outcomeExit again) === snd (outcomeExit outcome)
    [Map.lookup target (worldEntries rerun) | target <- targets] === [Map.lookup target (worldEntries world) | target <- targets]
  where
    -- Whether a request changes the journal, the runs, or the build, or starts a process.
    changes :: Event -> Bool
    changes event = case event of
        Appended{} -> True
        WroteDurably{} -> True
        RemovedRuns{} -> True
        RemovedTemporary{} -> True
        RanCabal{} -> True
        RanSuite{} -> True
        MadeNewDirectory{} -> True
        _ -> False

    fileBytes :: World -> FilePath -> Maybe ByteString
    fileBytes state path = case Map.lookup path (worldEntries state) of
        Just (RegularFile bytes) -> Just bytes
        _ -> Nothing

    -- The id and the status of each mutant of a native report, in the report's order.
    statusesIn :: ByteString -> Either String [(Text, Text)]
    statusesIn bytes = eitherDecodeStrict bytes >>= parseEither (withObject "report" (\report -> concat <$> (traverse fileStatuses =<< values report "files")))
      where
        fileStatuses :: Value -> Parser [(Text, Text)]
        fileStatuses = withObject "file" (\file -> traverse mutantStatus =<< values file "mutants")

        mutantStatus :: Value -> Parser (Text, Text)
        mutantStatus = withObject "mutant" (\mutant -> (,) <$> mutant .: "id" <*> mutant .: "status")

        values :: Object -> Key -> Parser [Value]
        values = (.:)

    missingRuns :: World -> [FilePath]
    missingRuns state = [run | record <- journalOf state, let run = runDirectory root (recordRun record), Map.lookup run (worldEntries state) /= Just Directory]

    headOr :: a -> [a] -> a
    headOr fallback values = maybe fallback fst (uncons values)

determinism :: PropertyT IO ()
determinism = do
    (_, generated, _, world) <- generatedCampaign
    assert (not (null [() | RanCabal{} <- worldLog world]))
    (_, again) <- evalEither (interpret (generatedWorld generated) (runCampaign ':' (generatedArguments generated)))
    worldLog again === worldLog world
    shuffled <- forAll (Gen.shuffle (worldEnvironment (generatedWorld generated)))
    (_, reordered) <- evalEither (interpret (generatedWorld generated){worldEnvironment = shuffled} (runCampaign ':' (generatedArguments generated)))
    worldLog reordered === worldLog world
