{-# LANGUAGE OverloadedStrings #-}

-- | The encoder of the native report, compared with a golden file written by hand from the format's rules.
module ReportTests (reportTests) where

import CompositionExamples (composedOf)
import Data.Aeson (Key, Value (Array, Object, String), eitherDecodeStrict, object, toJSON, withObject, (.:), (.:?), (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_, toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Typeable (typeOf)
import Infector.Core.CommandLine (RunOptions (RunOptions))
import Infector.Core.Duration (Microseconds, Nanoseconds)
import Infector.Core.EnvironmentChange (SearchPathItem (AddedSegment, InheritedSegment, InheritedValue), VariableChange (Removed, SetTo))
import Infector.Core.ExitStatus (ExitStatus (Interrupted))
import Infector.Core.Interruption (InterruptingSignal (Interrupt))
import Infector.Core.Report (
    BaselineStatus (BaselinePassed),
    CampaignProgress (BaselineBeyondOutputLimit, BaselineMeasured, CheckingMutants, InputsChanged, JournalDecided, JournalUnreadable, MutantMeasured, MutantsSelected, MutantsSelectedWithIgnored, ProvisioningPlugin, RunningBaselines, StaleDirective, SuitesChanged),
    Report (Report, reportFiles, reportSuites),
    ReportAnnotations (ReportAnnotations),
    ReportedMutant (ReportedMutant),
    SuiteExecution (SuiteExecution),
    SuiteRecord (SuiteRecord, suiteEnvironment, suiteExecutable, suiteWorkingDirectory),
    encodeReport,
    encodeReportWithAnnotations,
    encodeReportWithRejections,
    encodeStrykerReport,
    encodeStrykerWithAnnotations,
    progressLine,
    summaryLine,
    terminalReport,
    terminalReportWithReasons,
    terminalReportWithRuns,
 )
import Infector.Core.Result (MutantStatus (Duplicate, Equivalent, Ignored, Killed, NotActivated, NotReached, OutputLimit, Pending, Survived, Timeout), RunEnding (ExceededOutputLimit, Failed, Passed, TimedOut), RunObservation (RunObservation), Witness (Unwitnessed, Witnessed), renderMutantStatus, summarize)
import Infector.Core.Workspace (CampaignInput (ToolInput), mutantRunPaths)
import Infector.Protocol.Manifest (
    IgnoreDirective (IgnoreDirective),
    MutantRecord (
        MutantRecord,
        mutantBoundaryOperand,
        mutantDeclarationPath,
        mutantOccurrences,
        mutantOperator,
        mutantOriginal,
        mutantReplacement,
        mutantSpan,
        mutantVariant
    ),
    mutantRecordId,
 )
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId, parseOperatorId, parseSourcePath, renderMutantId, sourceSpan)
import Infector.Protocol.SourceText (sourceText, spanUtf16Columns)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase, (@?=))
import ToolFixtures (readToolFixture)

reportTests :: TestTree
reportTests =
    testGroup
        "report"
        [ testCase "encodes the example report as the golden file infector/fixtures/reports/example.json" $ do
            golden <- readToolFixture "reports/example.json"
            report <- exampleReport
            encodeReport report @?= golden
        , testCase "encodes an interrupted campaign's report as the golden file infector/fixtures/reports/interrupted.json, with the format number 4, the pending count, and the signal's status" $ do
            golden <- readToolFixture "reports/interrupted.json"
            report <- exampleReport
            let pending = report{reportFiles = fmap (map (\reported@(ReportedMutant record status) -> if status == Timeout then ReportedMutant record Pending else reported)) (reportFiles report)}
            encodeReportWithRejections (Just (Interrupted Interrupt)) Map.empty Map.empty pending @?= golden
        , testCase "counts each status above zero on the last line in the order of the statuses, pending last, and names an empty selection" $
            [summaryLine (summarize statuses) | statuses <- [replicate 20 Killed <> [Survived] <> replicate 44 NotReached <> replicate 24 Pending, [Pending, Duplicate, Killed], []]]
                @?= ["infector: 20 killed, 1 survived, 44 not-reached, 24 pending", "infector: 1 killed, 1 duplicate, 1 pending", "infector: 0 mutants selected"]
        , testCase "counts a pending mutant in the summary only when the report holds one, so a completed campaign's report keeps its bytes" $ do
            report <- exampleReport
            let keys bytes = either (const []) (\(summary :: Map Text Value) -> Map.keys summary) (eitherDecodeStrict bytes >>= parseEither (withObject "report" (.: "summary")))
            ("pending" `elem` keys (encodeReport report), ByteString.isInfixOf "\"format-number\": 2" (encodeReport report)) @?= (False, True)
        , testCase "maps every native outcome to a Stryker status and preserves inconclusive reasons" $ do
            path <- valid (parseSourcePath "src/Eligibility.hs")
            source <- readToolFixture "e2e/eligibility/src/Eligibility.hs" >>= maybe (assertFailure "invalid fixture source") pure . sourceText
            record <- mutantOf "comparison-boundary" (4, 31, 4, 33) "greater-equal-to-greater" ">=" ">"
            let encoded status = encodeStrykerReport (Map.singleton path source) (Report Map.empty (Map.singleton path [ReportedMutant record status]))
                outcomes :: [(MutantStatus, Text)]
                outcomes = [(Killed, "Killed"), (Survived, "Survived"), (NotReached, "NoCoverage"), (Ignored, "Ignored"), (NotActivated, "RuntimeError"), (Timeout, "RuntimeError"), (OutputLimit, "RuntimeError"), (Equivalent, "Ignored"), (Pending, "Pending")]
                verdict :: Value -> Parser (Text, Maybe Text)
                verdict = withObject "report" $ \report -> do
                    files <- report .: "files"
                    file <- files .: "src/Eligibility.hs"
                    mutants <- file .: "mutants"
                    case mutants of
                        [entry] -> (,) <$> entry .: "status" <*> entry .:? "statusReason"
                        _ -> fail "expected one mutant"
            mapM_
                ( \(status, expected) -> do
                    bytes <- valid (encoded status)
                    value <- valid (eitherDecodeStrict bytes)
                    parseEither verdict value @?= Right (expected :: Text, if expected == "RuntimeError" || status == Equivalent then Just (renderMutantStatus status) else Nothing)
                )
                outcomes
            survived <- valid (encoded Survived) >>= valid . eitherDecodeStrict
            golden <- readToolFixture "reports/stryker.json" >>= valid . eitherDecodeStrict
            (survived :: Value) @?= golden
            pending <- valid (encoded Pending) >>= valid . eitherDecodeStrict
            interrupted <- readToolFixture "reports/stryker-interrupted.json" >>= valid . eitherDecodeStrict
            (pending :: Value) @?= interrupted
            site <- valid (sourceSpan 3 1 3 40)
            let identifier = mutantRecordId path record
                annotations = ReportAnnotations (Map.singleton identifier identifier) (Map.singleton identifier "Callers rule out ties.") (Map.singleton path [IgnoreDirective site "Stale." Set.empty])
                annotated status = encodeStrykerWithAnnotations annotations (Map.singleton path source) (Report Map.empty (Map.singleton path [ReportedMutant record status]))
            for_ [(Ignored, "Ignored", Just "Callers rule out ties."), (Killed, "Killed", Nothing), (Equivalent, "Ignored", Just "equivalent"), (Duplicate, "Ignored", Just ("Duplicate of " <> renderMutantId identifier)), (Timeout, "RuntimeError", Just "timeout")] $ \(status, label, reason) -> do
                bytes <- valid (annotated status)
                value <- valid (eitherDecodeStrict bytes)
                (parseEither verdict value, ByteString.isInfixOf "Stale." bytes) @?= (Right (label, reason), False)
            annotated Survived @?= encoded Survived
        , testCase "writes ignore reasons and stale directives in format 5 and keeps a report without them unchanged" $ do
            path <- valid (parseSourcePath "src/Layout.hs")
            other <- valid (parseSourcePath "src/Other.hs")
            ignored <- mutant (2, 5, 2, 6) "plus-to-minus" "+" "-"
            killed <- mutant (3, 5, 3, 6) "minus-to-plus" "-" "+"
            site <- valid (sourceSpan 1 1 1 40)
            let report status = Report Map.empty (Map.fromList [(path, [ReportedMutant killed Killed, ReportedMutant ignored status]), (other, [])])
                reasons :: Map MutantId Text
                reasons = Map.fromList [(mutantRecordId path ignored, "Ties never occur. | \"Either\" order"), (mutantRecordId path killed, "Unused.")]
                stale = [IgnoreDirective site "Stale\nreason" Set.empty]
                encoded annotations = encodeReportWithAnnotations annotations BaselinePassed Map.empty Nothing Map.empty Map.empty . report
                members :: Value -> Parser (Int, [Maybe Text], Maybe Value, Maybe Value)
                members = withObject "report" $ \top -> do
                    files <- top .: "files"
                    case files of
                        [first, second] -> do
                            mutants <- first .: "mutants"
                            (,,,) <$> top .: "format-number" <*> traverse (.:? "ignore-reason") mutants <*> first .:? "stale-directives" <*> second .:? "stale-directives"
                        _ -> fail "expected two files"
                spanValue = object ["start-line" .= (1 :: Int), "start-column" .= (1 :: Int), "end-line" .= (1 :: Int), "end-column" .= (40 :: Int)]
                staleValue = toJSON [object ["span" .= spanValue, "reason" .= ("Stale\nreason" :: Text)]]
                parsed annotations status = parseEither members =<< eitherDecodeStrict (encoded annotations status)
            let overlapping = ReportAnnotations (Map.singleton (mutantRecordId path ignored) (mutantRecordId path killed)) reasons Map.empty
            encoded overlapping Ignored @?= encoded (ReportAnnotations Map.empty reasons Map.empty) Ignored
            encoded (ReportAnnotations Map.empty reasons (Map.singleton other [])) Killed @?= encodeReport (report Killed)
            encoded (ReportAnnotations Map.empty Map.empty (Map.singleton path [])) Ignored @?= encodeReport (report Ignored)
            parsed (ReportAnnotations Map.empty reasons Map.empty) Ignored @?= Right (5, [Just "Ties never occur. | \"Either\" order", Nothing], Nothing, Nothing)
            parsed (ReportAnnotations Map.empty Map.empty (Map.singleton path stale)) Pending @?= Right (5, [Nothing, Nothing], Just staleValue, Nothing)
            parsed (ReportAnnotations Map.empty Map.empty (Map.singleton other stale)) Killed @?= Right (5, [Nothing, Nothing], Nothing, Just staleValue)
        , testCase "gives a requested ignored mutant's reason inert on the terminal" $ do
            path <- valid (parseSourcePath "src/Layout.hs")
            record <- mutant (5, 14, 5, 15) "plus-to-minus" "+" "-"
            let identifier = mutantRecordId path record
                render requested = terminalReportWithReasons (Map.singleton identifier "Ties\nnever \x1b occur.") (RunOptions Nothing requested Nothing Nothing []) Map.empty Map.empty Map.empty (Report Map.empty (Map.singleton path [ReportedMutant record Ignored]))
            filter (Text.isPrefixOf "Test execution skipped") (render (Just identifier)) @?= ["Test execution skipped by ignore directive: Ties<U+000A>never <U+001B> occur."]
            filter (Text.isPrefixOf "Reached by:") (render (Just identifier)) @?= []
            render Nothing @?= ["infector: 1 ignored"]
        , testCase "counts one code unit for U+FFFF and two for U+10000 in the report viewer" $ do
            source <- maybe (assertFailure "invalid source") pure (sourceText (encodeUtf8 "\xFFFF\x10000"))
            site <- valid (sourceSpan 1 2 1 3)
            spanUtf16Columns source site @?= Just (2, 4)
        , testCase "renders complete lines on each side of a multiline edit" $ do
            path <- valid (parseSourcePath "Example.hs")
            let before :: Text
                before = "p &&\n\t  q"
                after = "not (" <> before <> ")"
            record <- mutant (1, 20, 2, 12) "" before after
            source <- maybe (assertFailure "invalid source") pure (sourceText (encodeUtf8 ("choose 😀 p q = if  " <> before <> " then x else y\n")))
            let output = terminalReport Nothing (Map.singleton path source) Map.empty (Report Map.empty (Map.singleton path [ReportedMutant record Survived]))
            take 4 (drop 1 output) @?= ["- choose 😀 p q = if  p &&", "- <U+0009>  q then x else y", "+ choose 😀 p q = if  not (p &&", "+ <U+0009>  q) then x else y"]
        , testCase "explains the skipped execution of an equivalent mutant" $ do
            path <- valid (parseSourcePath "Logic.hs")
            record <- mutantOf "boolean-connective" (3, 12, 3, 14) "and-to-or" "&&" "||"
            let report = Report Map.empty (Map.singleton path [ReportedMutant record Equivalent])
                output = terminalReport Nothing Map.empty Map.empty report
            filter (Text.isInfixOf "Test execution skipped") output @?= ["Test execution skipped by proof of equivalence."]
            filter (Text.isPrefixOf "Reached by:") output @?= []
            ByteString.isInfixOf "\"requires-run\"" (encodeReport report) @?= False
        , testCase "prints a replay command for every undetected or inconclusive status" $ do
            path <- valid (parseSourcePath "src/Layout.hs")
            record <- mutant (5, 14, 5, 15) "plus-to-minus" "+" "-"
            let identifier = mutantRecordId path record
                replay = "infector run --mutant " <> renderMutantId identifier
                render requested status = terminalReport requested Map.empty Map.empty (Report Map.empty (Map.singleton path [ReportedMutant record status]))
            mapM_
                ( \status -> do
                    let output = render Nothing status
                    assertEqual (Text.unpack (renderMutantStatus status)) (status `notElem` [Killed, Ignored]) (replay `elem` output)
                    (replay `elem` render (Just identifier) status) @?= True
                )
                [minBound .. maxBound]
            ("Reached by: none" `elem` render Nothing NotReached) @?= True
        , testCase "prints an operator example only for a survivor matching a built-in replacement" $ do
            path <- valid (parseSourcePath "Example.hs")
            builtin <- mutant (1, 1, 1, 2) "plus-to-minus" "+" "-"
            foreignOperator <- mutantOf "custom" (1, 1, 1, 2) "plus-to-minus" "+" "-"
            let printsExample record status =
                    "Generic GHCi operator example (original, mutant):"
                        `elem` terminalReport (Just (mutantRecordId path record)) Map.empty Map.empty (Report Map.empty (Map.singleton path [ReportedMutant record status]))
            mapM_ (\status -> printsExample builtin status @?= (status == Survived)) [minBound .. maxBound]
            mapM_ (\record -> printsExample record Survived @?= False) [foreignOperator, builtin{mutantVariant = "custom"}, builtin{mutantOriginal = "*"}, builtin{mutantReplacement = "/"}]
        , testCase "renders a qualified boundary with the literal and a closed Prelude comparison" $ do
            path <- valid (parseSourcePath "Example.hs")
            comparison <- mutantOf "comparison-boundary" (1, 1, 1, 5) "greater-equal-to-greater" "P.>=" "P.>"
            opposite <- mutantOf "comparison-negation" (1, 1, 1, 5) "greater-equal-to-less" "P.>=" "P.<"
            equality <- mutantOf "comparison-negation" (2, 1, 2, 5) "equal-to-not-equal" "P.==" "P./="
            let records = [ReportedMutant m{mutantBoundaryOperand = Just "'x'"} Survived | m <- [comparison, opposite, equality]]
                output = terminalReport Nothing Map.empty Map.empty (Report Map.empty (Map.singleton path records))
            filter (Text.isPrefixOf "('x'") output @?= ["('x' >= 'x', 'x' > 'x')", "('x' >= 'x', 'x' < 'x')", "('x' == 'x', 'x' /= 'x')"]
        , testCase "names the suite whose execution explains a kill or an inconclusive result" $ do
            path <- valid (parseSourcePath "src/Layout.hs")
            record <- mutant (5, 14, 5, 15) "plus-to-minus" "+" "-"
            let identifier = mutantRecordId path record
                paths = mutantRunPaths "campaign" identifier 1
                render ending witness status =
                    terminalReportWithRuns
                        (Map.singleton identifier (Map.fromList [("candidate", SuiteExecution (RunObservation ending witness) paths), ("passing", SuiteExecution (RunObservation Passed Witnessed) paths)]))
                        (Just identifier)
                        Map.empty
                        Map.empty
                        (Report Map.empty (Map.singleton path [ReportedMutant record status]))
                cases :: [(RunEnding, Witness, MutantStatus, Text)]
                cases =
                    [ (Failed, Witnessed, Killed, "Killed by: ")
                    , (Failed, Unwitnessed, NotActivated, "Activation not observed in: ")
                    , (Passed, Unwitnessed, NotActivated, "Activation not observed in: ")
                    , (TimedOut, Witnessed, Timeout, "Timed out in: ")
                    , (TimedOut, Unwitnessed, Timeout, "Timed out in: ")
                    , (ExceededOutputLimit, Witnessed, OutputLimit, "Output limit in: ")
                    , (ExceededOutputLimit, Unwitnessed, OutputLimit, "Output limit in: ")
                    ]
            mapM_
                ( \(ending, witness, status, label) -> do
                    let linesPrinted = render ending witness status
                    filter (Text.isPrefixOf label) linesPrinted @?= [label <> "candidate"]
                    filter (Text.isPrefixOf "Test stdout: ") linesPrinted @?= ["Test stdout: campaign/mutants/" <> renderMutantId identifier <> "/1/stdout"]
                )
                cases
            filter (Text.isPrefixOf "Test stdout: ") (render Passed Witnessed Survived) @?= []
        , testCase "lists terminal findings in source order even when their runs finish in another order" $ do
            path <- valid (parseSourcePath "src/Layout.hs")
            earlier <- mutant (2, 5, 2, 6) "plus-to-minus" "+" "-"
            later <- mutant (10, 3, 10, 4) "minus-to-plus" "-" "+"
            let report = Report Map.empty (Map.singleton path [ReportedMutant later Survived, ReportedMutant earlier Survived])
            map (Text.takeWhile (/= ' ')) (filter (Text.isPrefixOf "src/Layout.hs:") (terminalReport Nothing Map.empty Map.empty report))
                @?= ["src/Layout.hs:2:5", "src/Layout.hs:10:3"]
        , orderTests
        , emptyTests
        , progressTests
        ]

-- | The lines that a campaign writes while it runs, as exact text.
progressTests :: TestTree
progressTests =
    testGroup
        "progress"
        [ testCase "renders each line, a count of one in the singular, and only the counts above zero beside the measured count" $ do
            path <- valid (parseSourcePath "src/Text/Parsec/Char.hs")
            site <- valid (sourceSpan 120 35 120 37)
            identifier <- valid (parseMutantId "06096444d52ded14")
            map
                progressLine
                [ ProvisioningPlugin
                , CheckingMutants
                , RunningBaselines 4
                , RunningBaselines 1
                , BaselineMeasured "parsec:test:parsec-issue127" 100000000 5000000
                , BaselineMeasured "parsec:test:parsec-tests" 15100000000 45300000
                , MutantsSelected 45 44 0
                , MutantsSelected 1 0 0
                , MutantsSelected 2 0 3
                , MutantsSelected 3 1 2
                , MutantMeasured 1 45 Killed path site identifier 100000000
                , MutantMeasured 45 45 NotActivated path site identifier 15100000000
                , MutantMeasured 1 1 Duplicate path site identifier 0
                ]
                @?= [ "infector: building the bundled plugin, or reusing its cached build"
                    , "infector: checking the build's mutants"
                    , "infector: running 4 suites twice without a mutation"
                    , "infector: running 1 suite twice without a mutation"
                    , "infector: baseline parsec:test:parsec-issue127 0.1 s, deadline 5.0 s"
                    , "infector: baseline parsec:test:parsec-tests 15.1 s, deadline 45.3 s"
                    , "infector: 89 mutants selected: 45 to measure, 44 not-reached"
                    , "infector: 1 mutant selected: 1 to measure"
                    , "infector: 5 mutants selected: 2 to measure, 3 equivalent"
                    , "infector: 6 mutants selected: 3 to measure, 1 not-reached, 2 equivalent"
                    , "infector: [1/45] killed src/Text/Parsec/Char.hs:120:35 06096444d52ded14 0.1 s"
                    , "infector: [45/45] not-activated src/Text/Parsec/Char.hs:120:35 06096444d52ded14 15.1 s"
                    , "infector: [1/1] duplicate src/Text/Parsec/Char.hs:120:35 06096444d52ded14 0.0 s"
                    ]
        , testCase "renders a stale directive inert and counts ignored mutants among the selected ones" $ do
            path <- valid (parseSourcePath "src/A\nB.hs")
            site <- valid (sourceSpan 7 3 7 40)
            map progressLine [StaleDirective path site "Ties\nnever occur.", MutantsSelectedWithIgnored 2 1 3 4, MutantsSelectedWithIgnored 1 0 0 1]
                @?= [ "infector: stale ignore directive at src/A<U+000A>B.hs:7:3: Ties<U+000A>never occur."
                    , "infector: 10 mutants selected: 2 to measure, 1 not-reached, 4 ignored, 3 equivalent"
                    , "infector: 2 mutants selected: 1 to measure, 1 ignored"
                    ]
        , testCase "takes the times of a baseline and a mutant and a suite's deadline in the types of their units" $
            (show (typeOf BaselineMeasured), show (typeOf MutantMeasured))
                @?= ("Text -> Nanoseconds -> Microseconds -> CampaignProgress", "Int -> Int -> MutantStatus -> SourcePath -> SourceSpan -> MutantId -> Nanoseconds -> CampaignProgress")
        , testCase "rounds nanoseconds half up to tenths of a second and renders a negative time as zero" $ do
            path <- valid (parseSourcePath "src/Layout.hs")
            site <- valid (sourceSpan 1 1 1 2)
            identifier <- valid (parseMutantId "0123456789abcdef")
            let seconds :: Nanoseconds -> Text
                seconds elapsed = Text.unwords (drop 5 (Text.words (progressLine (MutantMeasured 1 1 Survived path site identifier elapsed))))
                deadline :: Microseconds -> Text
                deadline microseconds = Text.unwords (drop 6 (Text.words (progressLine (BaselineMeasured "layout:test:layout-test" 0 microseconds))))
            map seconds [0, 49999999, 50000000, 149999999, 150000000, 999999999, 1000000000, 15049999999, 15050000000, -1, -100000000]
                @?= ["0.0 s", "0.0 s", "0.1 s", "0.1 s", "0.2 s", "1.0 s", "1.0 s", "15.0 s", "15.1 s", "0.0 s", "0.0 s"]
            map deadline [5000000, 49999, 50000, 12345678] @?= ["5.0 s", "0.0 s", "0.1 s", "12.3 s"]
        , testCase "escapes a line feed and other steering characters in a path and a suite id" $ do
            path <- valid (parseSourcePath "src/A\nB\x1b.hs")
            site <- valid (sourceSpan 2 3 2 4)
            identifier <- valid (parseMutantId "0123456789abcdef")
            map progressLine [BaselineMeasured "layout:test:a\nb\x202e" 0 5000000, BaselineBeyondOutputLimit "layout:test:a\nb\x202e" 70000000, MutantMeasured 2 3 Timeout path site identifier 0, SuitesChanged ["layout:test:a\nb", "layout:test:c"] ["layout:test:d\ne"], JournalUnreadable "/work/a\nb/journal.jsonl"]
                @?= [ "infector: baseline layout:test:a<U+000A>b<U+202E> 0.0 s, deadline 5.0 s"
                    , "infector: baseline layout:test:a<U+000A>b<U+202E> wrote 70000000 bytes, beyond the output cap of 67108864 bytes, so its later runs can end as output-limit"
                    , "infector: [2/3] timeout src/A<U+000A>B<U+001B>.hs:2:3 0123456789abcdef 0.0 s"
                    , "infector: the executables of 3 suites changed since the journal or can't be read: layout:test:a<U+000A>b, layout:test:c, layout:test:d<U+000A>e (can't be read)"
                    , "infector: can't read the journal /work/a<U+000A>b/journal.jsonl, so this campaign takes none of its records"
                    ]
        , testCase "renders the journal's lines: what it decides, the inputs that changed, the suites that changed or can't be read, and a journal that can't be read" $
            map
                progressLine
                [ JournalDecided 20 45
                , JournalDecided 1 1
                , InputsChanged [ToolInput]
                , InputsChanged [minBound .. maxBound]
                , SuitesChanged ["parsec:test:parsec-tests"] []
                , SuitesChanged [] ["parsec:test:parsec-tests"]
                , SuitesChanged ["parsec:test:b"] ["parsec:test:a"]
                , JournalUnreadable "/work/layout/dist-infector/infector/journal.jsonl"
                ]
                @?= [ "infector: the journal decides 20 of the 45 mutants to measure"
                    , "infector: the journal decides 1 of the 1 mutant to measure"
                    , "infector: these inputs changed since the journal: tool"
                    , "infector: these inputs changed since the journal: tool, plugin, compiler, units, manifests, sources, environment"
                    , "infector: the executable of 1 suite changed since the journal: parsec:test:parsec-tests"
                    , "infector: the executable of 1 suite changed since the journal or can't be read: parsec:test:parsec-tests (can't be read)"
                    , "infector: the executables of 2 suites changed since the journal or can't be read: parsec:test:a (can't be read), parsec:test:b"
                    , "infector: can't read the journal /work/layout/dist-infector/infector/journal.jsonl, so this campaign takes none of its records"
                    ]
        ]

-- | The order of suites, variables, files, and mutants that arrive in another order.
orderTests :: TestTree
orderTests =
    testGroup
        "order"
        [ testCase "writes the suites in the ascending order of their ids by code point" $ do
            let suites :: Map Text SuiteRecord
                suites = Map.fromList [(suiteId, emptySuite) | suiteId <- ["layout:test:b", "layout:test:a", "Layout:test:a"]]
            encoded <- decoded Report{reportSuites = suites, reportFiles = Map.empty}
            textsAt ["suites"] "id" encoded @?= Just ["Layout:test:a", "layout:test:a", "layout:test:b"]
        , testCase "writes the variables, the composed variables, and the removed names in the ascending order of their names by code point" $ do
            let suite =
                    emptySuite
                        { suiteEnvironment =
                            Map.fromList
                                [ ("b-environment", SetTo "2")
                                , ("z-removed", Removed)
                                , ("b-search-path", composedOf (InheritedValue :| []))
                                , ("a-environment", SetTo "1")
                                , ("a-removed", Removed)
                                , ("A-search-path", composedOf (InheritedValue :| []))
                                , ("B-environment", SetTo "0")
                                , ("Y-removed", Removed)
                                ]
                        }
                bytes = encodeReport Report{reportSuites = Map.singleton "layout:test:layout-test" suite, reportFiles = Map.empty}
                names :: [ByteString]
                names = ["\"B-environment\"", "\"a-environment\"", "\"b-environment\"", "\"A-search-path\"", "\"b-search-path\"", "\"Y-removed\"", "\"a-removed\"", "\"z-removed\""]
            orderOfAppearance names bytes @?= names
        , testCase "writes the files in the ascending order of their paths by code point, so a file comes before the files of a directory with its name" $ do
            paths <- traverse (valid . parseSourcePath) ["src/Layout/Internal.hs", "src/Layout.hs", "app/Main.hs", "Setup.hs"]
            encoded <- decoded Report{reportSuites = Map.empty, reportFiles = Map.fromList [(path, []) | path <- paths]}
            textsAt ["files"] "path" encoded @?= Just ["Setup.hs", "app/Main.hs", "src/Layout.hs", "src/Layout/Internal.hs"]
        , testCase "writes a file's mutants in the order of a manifest's mutants, whatever order the list gives" $ do
            path <- valid (parseSourcePath "src/Layout.hs")
            ordered <-
                sequence
                    [ mutantOf "arithmetic-operator" (1, 1, 1, 2) "a" "+" "-"
                    , mutantOf "arithmetic-operator" (1, 1, 1, 2) "a" "+" "--"
                    , mutantOf "arithmetic-operator" (1, 1, 1, 2) "a" "-" "+"
                    , mutantOf "arithmetic-operator" (1, 1, 1, 3) "a" "+" "-"
                    , mutantOf "arithmetic-operator" (1, 1, 2, 1) "a" "+" "-"
                    , mutantOf "arithmetic-operator" (1, 1, 1, 2) "b" "+" "-"
                    , mutantOf "comparison-boundary" (1, 1, 1, 2) "a" "+" "-"
                    , mutantOf "arithmetic-operator" (1, 3, 1, 4) "a" "+" "-"
                    , mutantOf "arithmetic-operator" (2, 1, 2, 2) "a" "+" "-"
                    ]
            encoded <- decoded Report{reportSuites = Map.empty, reportFiles = Map.singleton path [ReportedMutant record Killed | record <- reverse ordered]}
            textsAt ["files", "mutants"] "id" encoded @?= Just [renderMutantId (mutantRecordId path record) | record <- ordered]
        , testCase "writes a mutant that the list gives twice twice" $ do
            path <- valid (parseSourcePath "src/Layout.hs")
            record <- mutant (6, 28, 6, 29) "plus-to-minus" "+" "-"
            encoded <- decoded Report{reportSuites = Map.empty, reportFiles = Map.singleton path [ReportedMutant record Killed, ReportedMutant record Killed]}
            fmap length (textsAt ["files", "mutants"] "id" encoded) @?= Just 2
        ]

-- | Empty collections, and the summary of a report without any mutant, as exact bytes.
emptyTests :: TestTree
emptyTests =
    testGroup
        "empty"
        [ testCase "encodes a report without suites and files with empty arrays and a summary of zeros with exit code 0" $
            encodeReport Report{reportSuites = Map.empty, reportFiles = Map.empty}
                @?= linesOf
                    ( [ "{"
                      , "  \"format\": \"infector-report\","
                      , "  \"format-number\": 2,"
                      , "  \"baseline\": \"passed\","
                      , "  \"suites\": [],"
                      ]
                        <> zeroSummary
                        <> [ "  \"files\": []"
                           , "}"
                           ]
                    )
        , testCase "encodes a suite without variables with {}, {}, and [], and a file without mutants with an empty array" $ do
            path <- valid (parseSourcePath "src/Layout.hs")
            encodeReport Report{reportSuites = Map.singleton "layout:test:layout-test" emptySuite, reportFiles = Map.singleton path []}
                @?= linesOf
                    ( [ "{"
                      , "  \"format\": \"infector-report\","
                      , "  \"format-number\": 2,"
                      , "  \"baseline\": \"passed\","
                      , "  \"suites\": ["
                      , "    {"
                      , "      \"id\": \"layout:test:layout-test\","
                      , "      \"executable\": \"/work/layout/layout-test\","
                      , "      \"working-directory\": \"/work/layout\","
                      , "      \"cabal-environment\": {},"
                      , "      \"cabal-search-paths\": {},"
                      , "      \"cabal-removed\": []"
                      , "    }"
                      , "  ],"
                      ]
                        <> zeroSummary
                        <> [ "  \"files\": ["
                           , "    {"
                           , "      \"path\": \"src/Layout.hs\","
                           , "      \"mutants\": [],"
                           , "      \"rejected\": []"
                           , "    }"
                           , "  ]"
                           , "}"
                           ]
                    )
        ]
  where
    zeroSummary :: [Text]
    zeroSummary =
        [ "  \"summary\": {"
        , "    \"killed\": 0,"
        , "    \"survived\": 0,"
        , "    \"not-reached\": 0,"
        , "    \"not-activated\": 0,"
        , "    \"timeout\": 0,"
        , "    \"output-limit\": 0,"
        , "    \"ignored\": 0,"
        , "    \"equivalent\": 0,"
        , "    \"score\": {"
        , "      \"numerator\": 0,"
        , "      \"denominator\": 0"
        , "    },"
        , "    \"exit-code\": 0"
        , "  },"
        ]

    -- The UTF-8 bytes of these lines, each ended by a line feed.
    linesOf :: [Text] -> ByteString
    linesOf = encodeUtf8 . Text.unlines

-- | A suite at a fixed path without a changed variable.
emptySuite :: SuiteRecord
emptySuite =
    SuiteRecord
        { suiteExecutable = "/work/layout/layout-test"
        , suiteWorkingDirectory = "/work/layout"
        , suiteEnvironment = Map.empty
        }

-- | The report's encoding, parsed as JSON.
decoded :: Report -> IO Value
decoded report = either (\problem -> assertFailure ("expected the encoding to parse as JSON, but " <> problem)) pure (eitherDecodeStrict (encodeReport report))

{- | The texts of one member in the objects that a path of array members leads to, in their order.
Each step of the path names a member that holds an array of objects, and the elements of every array take part.
-}
textsAt :: [Key] -> Key -> Value -> Maybe [Text]
textsAt steps final value = case steps of
    [] -> case value of
        Object members -> case KeyMap.lookup final members of
            Just (String text) -> Just [text]
            _ -> Nothing
        _ -> Nothing
    step : rest -> case value of
        Object members -> case KeyMap.lookup step members of
            Just (Array elements) -> concat <$> traverse (textsAt rest final) (toList elements)
            _ -> Nothing
        _ -> Nothing

-- | The needles that occur in the bytes, in the order of their first occurrence.
orderOfAppearance :: [ByteString] -> ByteString -> [ByteString]
orderOfAppearance needles bytes = map snd (sortOn fst [(ByteString.length before, needle) | needle <- needles, let (before, after) = ByteString.breakSubstring needle bytes, not (ByteString.null after)])

{- | Two suites, one with all three types of search-path items and two removed names, and three files, one of them without mutants.
The mutants of @src/Layout.hs@ arrive out of their order, and a survived and a not-reached mutant make the exit code 1.
-}
exampleReport :: IO Report
exampleReport = do
    mainPath <- valid (parseSourcePath "app/Main.hs")
    layoutPath <- valid (parseSourcePath "src/Layout.hs")
    internalPath <- valid (parseSourcePath "src/Layout/Internal.hs")
    notReached <- mutant (5, 14, 5, 15) "plus-to-minus" "+" "-"
    killed <- mutant (6, 28, 6, 29) "plus-to-minus" "+" "-"
    survived <- mutant (9, 15, 9, 16) "minus-to-plus" "-" "+"
    timedOut <- mutant (12, 20, 12, 21) "plus-to-minus" "+" "-"
    ignored <- mutant (15, 9, 15, 10) "plus-to-minus" "+" "-"
    pure
        Report
            { reportSuites =
                Map.fromList
                    [ ("layout:test:layout-test", testSuite)
                    , ("layout:test:layout-doctest", doctestSuite)
                    ]
            , reportFiles =
                Map.fromList
                    [ (layoutPath, [ReportedMutant timedOut Timeout, ReportedMutant killed Killed, ReportedMutant ignored Ignored, ReportedMutant survived Survived])
                    , (internalPath, [])
                    , (mainPath, [ReportedMutant notReached NotReached])
                    ]
            }
  where
    testSuite :: SuiteRecord
    testSuite =
        SuiteRecord
            { suiteExecutable = Text.unpack (buildDirectory <> "/t/layout-test/build/layout-test/layout-test")
            , suiteWorkingDirectory = "/work/layout"
            , suiteEnvironment =
                Map.fromList
                    [ ("layout_datadir", SetTo "/work/layout/.")
                    , ("XDG_DATA_DIRS", composedOf (AddedSegment "/work/layout/share" :| [InheritedValue]))
                    , ("DYLD_LIBRARY_PATH", Removed)
                    , ("HASKELL_DIST_DIR", SetTo (relativeBuildDirectory <> "/t/layout-test"))
                    , ("PATH", composedOf (AddedSegment (buildDirectory <> "/x/layout-tool/build/layout-tool") :| [InheritedSegment 0, InheritedSegment 2]))
                    , ("DYLD_INSERT_LIBRARIES", Removed)
                    ]
            }

    doctestSuite :: SuiteRecord
    doctestSuite =
        SuiteRecord
            { suiteExecutable = Text.unpack (buildDirectory <> "/t/layout-doctest/build/layout-doctest/layout-doctest")
            , suiteWorkingDirectory = "/work/layout"
            , suiteEnvironment = Map.fromList [("HASKELL_DIST_DIR", SetTo (relativeBuildDirectory <> "/t/layout-doctest")), ("layout_datadir", SetTo "/work/layout/.")]
            }

    relativeBuildDirectory :: Text
    relativeBuildDirectory = "dist-infector/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0"

    buildDirectory :: Text
    buildDirectory = "/work/layout/" <> relativeBuildDirectory

-- | A mutant of the arithmetic operator with this span, variant, original text, and replacement text.
mutant :: (Int, Int, Int, Int) -> Text -> Text -> Text -> IO MutantRecord
mutant = mutantOf "arithmetic-operator"

-- | A mutant of this operator with this span, variant, original text, and replacement text.
mutantOf :: Text -> (Int, Int, Int, Int) -> Text -> Text -> Text -> IO MutantRecord
mutantOf operatorId (startLine, startColumn, endLine, endColumn) variant original replacement = do
    operator <- valid (parseOperatorId operatorId)
    site <- valid (sourceSpan startLine startColumn endLine endColumn)
    pure
        MutantRecord
            { mutantOperator = operator
            , mutantVariant = variant
            , mutantSpan = site
            , mutantOriginal = original
            , mutantReplacement = replacement
            , mutantDeclarationPath = "layout" :| []
            , mutantOccurrences = 1
            , mutantBoundaryOperand = Nothing
            }

valid :: (Show rejection) => Either rejection a -> IO a
valid = either (\rejection -> assertFailure ("a report fixture holds a rejected field: " <> show rejection)) pure
