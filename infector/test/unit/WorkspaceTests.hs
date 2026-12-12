{-# LANGUAGE OverloadedStrings #-}

-- | The paths of a campaign's workspace below a synthetic project root, and the journal that the workspace keeps.
module WorkspaceTests (workspaceTests) where

import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Hedgehog (Gen, PropertyT, cover, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Core.Result (RunEnding (Failed, Passed), RunObservation (RunObservation), Witness (Unwitnessed, Witnessed))
import Infector.Core.Workspace (
    BaselineOutputPaths (BaselineOutputPaths),
    CampaignInput (SourcesInput, ToolInput),
    CampaignInputs,
    JournalLine (JournalEntry, MalformedLine, UnknownFormat),
    JournalRecord (JournalRecord, recordExecutable, recordInputs, recordMutant, recordObservation, recordRun, recordSuite),
    JournalReuse (JournalReuse),
    MutantRunPaths (MutantRunPaths),
    baselineOutputPaths,
    baselineTraceDirectory,
    buildDirectory,
    campaignInputs,
    captureDirectory,
    decodeJournal,
    earlierRuns,
    encodeJournalRecord,
    gitignoreContent,
    gitignorePath,
    isManifestFile,
    journalPath,
    journalReuse,
    journalRunPaths,
    manifestDirectory,
    mutantRunPaths,
    numberedSuites,
    planPath,
    runDirectory,
    runsDirectory,
    sessionFilePath,
 )
import Infector.Protocol.Digest (Digest, digestOf, parseDigest, renderDigest)
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId)
import Infector.Protocol.Session (sessionDigest, sessionFileName)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

workspaceTests :: TestTree
workspaceTests =
    testGroup
        "workspace"
        [ testCase "places the build directory, its .gitignore, the plan, and the manifests' directory below the root" $
            (buildDirectory root, gitignorePath root, planPath root, manifestDirectory root)
                @?= ("/work/layout/dist-infector", "/work/layout/dist-infector/.gitignore", "/work/layout/dist-infector/cache/plan.json", "/work/layout/dist-infector/build")
        , testCase "writes * and a line feed into the .gitignore" $
            gitignoreContent @?= "*\n"
        , testCase "takes a file whose name ends in .infector.json as a manifest" $
            [(name, isManifestFile name) | (name, _) <- manifestNames] @?= manifestNames
        , testCase "places the session file below sessions with the name of its digest" $ do
            let digest = sessionDigest "session"
            sessionFilePath root digest @?= "/work/layout/dist-infector/infector/sessions/" <> sessionFileName digest
        , testCase "places a run's directory below runs under its id, and the capture directory in it" $ do
            run <- runId "0123456789abcdef"
            (runsDirectory root, runDirectory root run, captureDirectory (runDirectory root run))
                @?= ("/work/layout/dist-infector/infector/runs", "/work/layout/dist-infector/infector/runs/0123456789abcdef", "/work/layout/dist-infector/infector/runs/0123456789abcdef/captures")
        , testCase "numbers the suites from 1 in the ascending order of their ids" $
            Map.toList (numberedSuites (Map.fromList [("layout:test:b", 'b'), ("layout:test:a", 'a'), ("other:test:a", 'o')])) @?= [("layout:test:a", (1, 'a')), ("layout:test:b", (2, 'b')), ("other:test:a", (3, 'o'))]
        , testCase "places a baseline's trace directory and a mutant run's files in a run's directory" $ do
            mutant <- either (assertFailure . show) pure (parseMutantId "fedcba9876543210")
            (baselineTraceDirectory "/work/run" 2, mutantRunPaths "/work/run" mutant 3)
                @?= ("/work/run/baseline/2", MutantRunPaths "/work/run/mutants/fedcba9876543210/3/trace" "/work/run/mutants/fedcba9876543210/3/stdout" "/work/run/mutants/fedcba9876543210/3/stderr")
        , testCase "places a baseline's output files beside its trace directory, never inside it" $
            baselineOutputPaths "/work/run" 2 @?= BaselineOutputPaths "/work/run/baseline/2.stdout" "/work/run/baseline/2.stderr"
        , testCase "takes the other run ids among the entries of runs as earlier runs, in ascending order" $ do
            run <- runId "0123456789abcdef"
            digitsOf (earlierRuns run ["fedcba9876543210", "0123456789abcdef", "notes", "FEDCBA9876543210", ".DS_Store", "0000000000000001", "0123456789abcde", "fedcba9876543210"])
                @?= ["0000000000000001", "fedcba9876543210"]
        , testProperty "never takes the current run or another name as an earlier run, and takes every other run id" (property earlier)
        , testGroup
            "journal"
            [ testCase "places the journal beside the runs directory, and a record's output files in the run that it names" $ do
                record <- sampleRecord
                (journalPath root, journalRunPaths root record)
                    @?= ("/work/layout/dist-infector/infector/journal.jsonl", MutantRunPaths "/work/layout/dist-infector/infector/runs/fedcba9876543210/mutants/0123456789abcdef/2/trace" "/work/layout/dist-infector/infector/runs/fedcba9876543210/mutants/0123456789abcdef/2/stdout" "/work/layout/dist-infector/infector/runs/fedcba9876543210/mutants/0123456789abcdef/2/stderr")
            , testCase "encodes a record as one line of JSON with its format number, its pair, its executable, its inputs, its run, and its observation" $ do
                record <- sampleRecord
                encodeJournalRecord record @?= sampleLine
            , testProperty "decodes each record that it encodes, each on a line of its own, whatever the suite's id holds" (property roundTrip)
            , testProperty "takes an incomplete last line as absent and keeps every complete record before it" (property tornTail)
            , testCase "decodes a line of another format number and each line that holds no record of this format as its own outcome" malformedLines
            , testCase "reuses the newest record of a pair whose inputs, executable, and run hold, and keeps it alone in the journal" newestRecord
            , testCase "names the inputs in which the newest record differs, and with equal inputs each suite whose newest record has another executable" changes
            , testCase "keeps the requested mutant's records and reuses none of them" requestedMutant
            , testProperty "reuses the same records of distinct pairs in any order of the journal" (property anyOrder)
            ]
        ]
  where
    root :: FilePath
    root = "/work/layout"

    manifestNames :: [(FilePath, Bool)]
    manifestNames =
        [ ("/work/layout/dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0/build/Layout.infector.json", True)
        , ("Layout.infector.json", True)
        , ("Layout.json", False)
        , ("Layout.infector.json.tmp", False)
        , ("infector.json", False)
        ]

-- | The digits of run ids, in their order.
digitsOf :: [RunId] -> [String]
digitsOf runs = [Text.unpack (renderDigest digest) | RunId digest <- runs]

runId :: Text -> IO RunId
runId digits = either (\rejection -> assertFailure ("expected a run id, but got " <> show rejection)) (pure . RunId) (parseDigest digits)

-- | Entries of the runs directory: run ids, the current one often among them, and other names.
earlier :: PropertyT IO ()
earlier = do
    current <- forAll genRunDigits
    entries <- forAll (Gen.list (Range.linear 0 6) (Gen.frequency [(1, pure current), (3, genRunDigits), (2, Gen.element ["notes", ".DS_Store", "FEDCBA9876543210", "0123"])]))
    run <- evalEither (RunId <$> parseDigest (Text.pack current))
    cover 10 "the current run is among the entries" (current `elem` entries)
    cover 10 "another run is among the entries" (any (\entry -> entry /= current && isRunId entry) entries)
    digitsOf (earlierRuns run entries) === sort [entry | entry <- Set.toList (Set.fromList entries), entry /= current, isRunId entry]
  where
    genRunDigits :: Gen String
    genRunDigits = Gen.string (Range.singleton 16) (Gen.element ("0123456789abcdef" :: String))

    isRunId :: FilePath -> Bool
    isRunId entry = length entry == 16 && all (`elem` ("0123456789abcdef" :: String)) entry

digestOfDigits :: Text -> IO Digest
digestOfDigits digits = either (\rejection -> assertFailure ("expected a digest, but got " <> show rejection)) pure (parseDigest digits)

mutantOfDigits :: Text -> IO MutantId
mutantOfDigits digits = either (\rejection -> assertFailure ("expected a mutant id, but got " <> show rejection)) pure (parseMutantId digits)

-- | The digest of each input, which counts up from 1 in the order of the inputs.
literalDigests :: IO (CampaignInput -> Digest)
literalDigests = do
    digests <- traverse (\input -> (input,) <$> digestOfDigits (Text.justifyRight 16 '0' (Text.pack (show (fromEnum input + 1))))) [minBound .. maxBound]
    pure (\input -> fromMaybe (digestOf "") (lookup input digests))

-- | The record of the killed run of mutant @0123456789abcdef@ in the suite with the number 2 of run @fedcba9876543210@.
sampleRecord :: IO JournalRecord
sampleRecord = do
    mutant <- mutantOfDigits "0123456789abcdef"
    executable <- digestOfDigits "1111111111111111"
    inputs <- campaignInputs <$> literalDigests
    run <- RunId <$> digestOfDigits "fedcba9876543210"
    pure (JournalRecord mutant "layout:test:layout-test" executable inputs run 2 (RunObservation Failed Witnessed))

sampleLine :: ByteString.ByteString
sampleLine = "{\"format\":1,\"mutant\":\"0123456789abcdef\",\"suite\":\"layout:test:layout-test\",\"executable\":\"1111111111111111\",\"inputs\":{\"tool\":\"0000000000000001\",\"plugin\":\"0000000000000002\",\"compiler\":\"0000000000000003\",\"units\":\"0000000000000004\",\"manifests\":\"0000000000000005\",\"sources\":\"0000000000000006\",\"environment\":\"0000000000000007\"},\"run\":\"fedcba9876543210\",\"number\":2,\"ending\":\"failed\",\"witness\":\"witnessed\"}\n"

genDigest :: Gen Digest
genDigest = digestOf <$> Gen.bytes (Range.linear 0 8)

genInputs :: Gen CampaignInputs
genInputs = do
    digests <- traverse (\input -> (input,) <$> genDigest) [minBound .. maxBound]
    pure (campaignInputs (\input -> fromMaybe (digestOf "") (lookup input digests)))

genRecord :: Gen JournalRecord
genRecord = do
    mutant <- Gen.mapMaybe (either (const Nothing) Just . parseMutantId) (Gen.text (Range.singleton 16) (Gen.element ("0123456789abcdef" :: String)))
    let part :: Gen Text
        part = Gen.text (Range.linear 0 6) (Gen.frequency [(5, Gen.alphaNum), (1, Gen.element (":-\r\"\\\t/\x1F\x7F\xE9\x6F22" :: String))])
    suite <- Gen.frequency [(2, part), (1, (\before after -> before <> "\n" <> after) <$> part <*> part)]
    JournalRecord mutant suite
        <$> genDigest
        <*> genInputs
        <*> (RunId <$> genDigest)
        <*> Gen.int (Range.linear 1 40)
        <*> (RunObservation <$> Gen.enumBounded <*> Gen.enumBounded)

roundTrip :: PropertyT IO ()
roundTrip = do
    records <- forAll (Gen.list (Range.linear 0 5) genRecord)
    cover 10 "a suite's id holds a line feed" (any (Text.isInfixOf "\n" . recordSuite) records)
    [(Char8.count '\n' line, Char8.last line) | line <- map encodeJournalRecord records] === map (const (1, '\n')) records
    decodeJournal (foldMap encodeJournalRecord records) === map JournalEntry records

tornTail :: PropertyT IO ()
tornTail = do
    records <- forAll (Gen.list (Range.linear 0 4) genRecord)
    torn <- forAll genRecord
    let line = encodeJournalRecord torn
    cut <- forAll (Gen.int (Range.linear 0 (ByteString.length line - 1)))
    decodeJournal (foldMap encodeJournalRecord records <> ByteString.take cut line) === map JournalEntry records

-- | The sample line with one change of its text.
changed :: Text -> Text -> ByteString.ByteString
changed from to = encodeUtf8 (Text.replace from to (decodeUtf8 sampleLine))

malformedLines :: Assertion
malformedLines = do
    record <- sampleRecord
    let outcomes =
            [ ("not json\n", MalformedLine)
            , ("{}\n", MalformedLine)
            , ("\n", MalformedLine)
            , ("[1]\n", MalformedLine)
            , (changed "\"format\":1" "\"format\":2", UnknownFormat 2)
            , (changed "\"format\":1" "\"format\":\"1\"", MalformedLine)
            , (changed "\"number\":2" "\"number\":0", MalformedLine)
            , (changed "\"ending\":\"failed\"" "\"ending\":\"crashed\"", MalformedLine)
            , (changed "\"witness\":\"witnessed\"" "\"witness\":true", MalformedLine)
            , (changed "\"run\":\"fedcba9876543210\"" "\"run\":\"FEDCBA9876543210\"", MalformedLine)
            , (changed "\"mutant\":\"0123456789abcdef\"" "\"mutant\":\"0123\"", MalformedLine)
            , (changed "\"environment\":\"0000000000000007\"" "\"environment\":\"0000000000000007\",\"cap\":\"0000000000000008\"", MalformedLine)
            , (changed ",\"environment\":\"0000000000000007\"" "", MalformedLine)
            , (changed ",\"witness\":\"witnessed\"" ",\"witness\":\"witnessed\",\"extra\":1", MalformedLine)
            , (changed ",\"witness\":\"witnessed\"" "", MalformedLine)
            ]
    [decodeJournal bytes | (bytes, _) <- outcomes] @?= [[outcome] | (_, outcome) <- outcomes]
    decodeJournal (sampleLine <> "not json\n" <> changed "\"format\":1" "\"format\":7" <> sampleLine) @?= [JournalEntry record, MalformedLine, UnknownFormat 7, JournalEntry record]

{- | Six records of the sample's pair, inputs, and executable, unless a record says otherwise.
The first two are of one pair in two present runs, and the second is newer.
The third names a run that's absent, the fourth another executable, the fifth a suite that the campaign lacks, and the sixth another tool and other sources.
-}
sixRecords :: IO (JournalRecord, JournalRecord, JournalRecord, JournalRecord, JournalRecord, JournalRecord)
sixRecords = do
    record <- sampleRecord
    other <- mutantOfDigits "00000000000000ff"
    present <- RunId <$> digestOfDigits "0000000000000aaa"
    absent <- RunId <$> digestOfDigits "0000000000000bbb"
    executable <- digestOfDigits "2222222222222222"
    literal <- literalDigests
    let otherInputs = campaignInputs (\input -> if input `elem` [ToolInput, SourcesInput] then digestOf "other" else literal input)
    pure
        ( record{recordRun = present}
        , record{recordObservation = RunObservation Passed Unwitnessed}
        , record{recordMutant = other, recordRun = absent}
        , record{recordMutant = other, recordExecutable = executable}
        , record{recordSuite = "layout:test:gone"}
        , record{recordInputs = otherInputs}
        )

-- | The campaign's view: the sample's inputs, the suite's executable, and the two present runs.
reuseOf :: Maybe MutantId -> [JournalRecord] -> IO JournalReuse
reuseOf requested records = do
    record <- sampleRecord
    present <- traverse digestOfDigits ["0000000000000aaa", "fedcba9876543210"]
    pure (journalReuse (recordInputs record) (Map.singleton (recordSuite record) (recordExecutable record)) (Set.fromList (map RunId present)) requested records)

newestRecord :: Assertion
newestRecord = do
    (older, newer, absentRun, otherExecutable, goneSuite, _) <- sixRecords
    reuse <- reuseOf Nothing [older, absentRun, newer, otherExecutable, goneSuite]
    reuse @?= JournalReuse [newer] (Map.singleton (recordMutant newer, recordSuite newer) newer) [] [recordSuite newer]

changes :: Assertion
changes = do
    (older, newer, _, otherExecutable, goneSuite, otherInputs) <- sixRecords
    afterOtherInputs <- reuseOf Nothing [older, newer, otherInputs]
    afterOtherExecutable <- reuseOf Nothing [otherInputs, older, otherExecutable]
    afterGoneSuite <- reuseOf Nothing [newer, goneSuite]
    empty <- reuseOf Nothing []
    afterOtherInputs @?= JournalReuse [newer] (Map.singleton (recordMutant newer, recordSuite newer) newer) [ToolInput, SourcesInput] []
    afterOtherExecutable @?= JournalReuse [older] (Map.singleton (recordMutant older, recordSuite older) older) [] [recordSuite older]
    afterGoneSuite @?= JournalReuse [newer] (Map.singleton (recordMutant newer, recordSuite newer) newer) [] []
    empty @?= JournalReuse [] Map.empty [] []

requestedMutant :: Assertion
requestedMutant = do
    (older, newer, _, _, _, _) <- sixRecords
    reuse <- reuseOf (Just (recordMutant older)) [older, newer]
    reuse @?= JournalReuse [newer] Map.empty [] []

{- | Records of distinct pairs, each with the campaign's inputs, its suite's executable, and a present run, as a parallel scheduler could append them.
Every order of them gives the same kept and reused records.
-}
anyOrder :: PropertyT IO ()
anyOrder = do
    inputs <- forAll genInputs
    records <- forAll (Gen.list (Range.linear 0 6) genRecord)
    let byPair = Map.fromList [((recordMutant record, recordSuite record), record{recordInputs = inputs}) | record <- records]
        matching = Map.elems byPair
        executables = Map.fromList [(recordSuite record, recordExecutable record) | record <- matching]
        present = Set.fromList (map recordRun matching)
        consistent = [record | record <- matching, Map.lookup (recordSuite record) executables == Just (recordExecutable record)]
    shuffled <- forAll (Gen.shuffle consistent)
    cover 10 "two records or more" (length consistent >= 2)
    keptAndReused (journalReuse inputs executables present Nothing shuffled) === keptAndReused (journalReuse inputs executables present Nothing consistent)
    keptAndReused (journalReuse inputs executables present Nothing consistent) === (sort (map show consistent), Map.fromList [((recordMutant record, recordSuite record), record) | record <- consistent])
  where
    keptAndReused :: JournalReuse -> ([String], Map.Map (MutantId, Text) JournalRecord)
    keptAndReused (JournalReuse kept reused _ _) = (sort (map show kept), reused)
