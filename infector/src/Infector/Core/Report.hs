{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The native JSON report of a campaign: its suites, how to run each of them outside cabal, and the result of every mutant.
The encoder counts the listed mutants and records the campaign's exit code.
-}
module Infector.Core.Report (
    Report (..),
    SuiteRecord (..),
    ReportedMutant (..),
    SuiteExecution (..),
    SuiteExecutions,
    encodeReport,
    encodeReportWithRuns,
    encodeReportWithRejections,
    encodeReportWithSources,
    BaselineStatus (..),
    encodeReportWithBaseline,
    encodeReportWithDuplicates,
    ReportAnnotations (..),
    encodeReportWithAnnotations,
    encodeStrykerWithDuplicates,
    encodeStrykerWithAnnotations,
    encodeStrykerReport,
    terminalReport,
    terminalReportWithRuns,
    terminalReportForRun,
    terminalReportWithReasons,
    terminalReportUnder,
    summaryLine,
    CampaignProgress (..),
    progressLine,
) where

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.CommandLine (Grouping (MeasureIndividually), JournalUse (ReuseJournal), RunOptions (RunOptions, optionMutant), RunSettings (RunSettings), replayCommandUnder)
import Infector.Core.Duration (Microseconds, Nanoseconds (nanosecondsCount), inNanoseconds)
import Infector.Core.EnvironmentChange (
    VariableChange (ComposedOf, Removed, SetTo),
    compositionJson,
 )
import Infector.Core.ExitStatus (ExitStatus, completedExitStatus, exitStatusCode)
import Infector.Core.InertText (LineFeeds (EscapeLineFeeds), inertText)
import Infector.Core.Result (MutantStatus (Duplicate, Equivalent, Ignored, Killed, NotActivated, NotReached, OutputLimit, Pending, Survived, Timeout), RunObservation, Summary, observationStatus, renderMutantStatus, summarize, summaryCount, summaryScore)
import Infector.Core.SuiteRun (outputLimitBytes)
import Infector.Core.Workspace (CampaignInput, MutantRunPaths (mutantRunStandardError, mutantRunStandardOutput), inputName)
import Infector.Protocol.Json (Json (JsonArray, JsonNumber, JsonObject, JsonString), renderJson)
import Infector.Protocol.Manifest (IgnoreDirective (directiveReason, directiveSpan), MutantRecord (mutantBoundaryOperand, mutantOperator, mutantOriginal, mutantReplacement, mutantSpan, mutantVariant), RejectedCandidate, directiveMembers, mutantKeyMembers, mutantOrder, mutantRecordId, reportedCandidateJson)
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, SourceSpan, renderMutantId, renderOperatorId, renderSourcePath, spanEndLine, spanStartColumn, spanStartLine)
import Infector.Protocol.OperatorCatalog (OperatorSwap (swapExample, swapOriginal, swapReplacement), swapForPatch, usesComparisonOperand)
import Infector.Protocol.SourceText (SourceText, sourceContents, spanContext, spanText, spanUtf16Columns)

-- | The suites of a campaign and the mutants of each mutable file.
type Report :: Type
data Report = Report
    { reportSuites :: Map Text SuiteRecord
    -- ^ The suites by their ids, such as @layout:test:layout-test@.
    , reportFiles :: Map SourcePath [ReportedMutant]
    -- ^ The mutants of each mutable file, which may have none.
    }
    deriving stock (Show)

-- | A test suite of the campaign and how to run it outside cabal.
type SuiteRecord :: Type
data SuiteRecord = SuiteRecord
    { suiteExecutable :: FilePath
    -- ^ The absolute path of the suite's executable.
    , suiteWorkingDirectory :: FilePath
    -- ^ The directory where cabal ran the suite.
    , suiteEnvironment :: Map Text VariableChange
    -- ^ Each variable that cabal changed for the suite, with its one change.
    }
    deriving stock (Show)

-- | A mutant and its result.
type ReportedMutant :: Type
data ReportedMutant = ReportedMutant
    { reportedRecord :: MutantRecord
    , reportedStatus :: MutantStatus
    }
    deriving stock (Eq, Show)

-- | One actual execution and its captured streams.
type SuiteExecution :: Type
data SuiteExecution = SuiteExecution RunObservation MutantRunPaths

-- | Recorded executions indexed first by mutant ID and then by suite ID.
type SuiteExecutions :: Type
type SuiteExecutions = Map MutantId (Map Text SuiteExecution)

-- | Show undetected and inconclusive changes, and any result requested by ID.
terminalReport :: Maybe MutantId -> Map SourcePath SourceText -> Map MutantId (Map Text suite) -> Report -> [Text]
terminalReport = terminalReportWithRuns Map.empty

-- | Render findings with captured output paths for suites whose observations explain a diagnostic.
terminalReportWithRuns :: SuiteExecutions -> Maybe MutantId -> Map SourcePath SourceText -> Map MutantId (Map Text suite) -> Report -> [Text]
terminalReportWithRuns executions requested = terminalReportForRun (RunOptions Nothing requested Nothing Nothing []) executions

-- | Print findings with a replay command for the campaign's selected sources.
terminalReportForRun :: RunOptions -> SuiteExecutions -> Map SourcePath SourceText -> Map MutantId (Map Text suite) -> Report -> [Text]
terminalReportForRun = terminalReportWithReasons Map.empty

-- | Give the reason of a requested ignored mutant instead of its reach.
terminalReportWithReasons :: Map MutantId Text -> RunOptions -> SuiteExecutions -> Map SourcePath SourceText -> Map MutantId (Map Text suite) -> Report -> [Text]
terminalReportWithReasons = terminalReportUnder (RunSettings MeasureIndividually ReuseJournal 1)

-- | Repeat in each replay command the suites and the timeout options that the campaign's settings got from the command line.
terminalReportUnder :: RunSettings -> Map MutantId Text -> RunOptions -> SuiteExecutions -> Map SourcePath SourceText -> Map MutantId (Map Text suite) -> Report -> [Text]
terminalReportUnder settings reasons options executions sources reach report =
    concat
        [ details path record status
        | (path, mutants) <- Map.toAscList (reportFiles report)
        , ReportedMutant record status <- sortOn (mutantOrder . reportedRecord) mutants
        , status `notElem` [Killed, Ignored] || Just (mutantRecordId path record) == optionMutant options
        ]
        <> [summaryLine (summarize [reportedStatus mutant | mutants <- Map.elems (reportFiles report), mutant <- mutants])]
  where
    number :: Int -> Text
    number = Text.pack . show
    safe = inertText EscapeLineFeeds . Text.unpack
    details path record status =
        [ safe (renderSourcePath path) <> ":" <> number (spanStartLine site) <> ":" <> number (spanStartColumn site) <> "  " <> renderMutantStatus status <> " " <> identifier
        ]
            <> map (("- " <>) . safe) (Text.splitOn "\n" before)
            <> map (("+ " <>) . safe) (Text.splitOn "\n" after)
            <> [execution]
            <> concat
                [ [label <> safe suite, "Test stdout: " <> pathText (mutantRunStandardOutput paths), "Test stderr: " <> pathText (mutantRunStandardError paths)]
                | Just label <- [diagnosticLabel status]
                , (suite, SuiteExecution observation paths) <- Map.toAscList (Map.findWithDefault Map.empty mutant executions)
                , observationStatus observation == status
                ]
            <> concat [exampleLines swap | status == Survived, Just swap <- [swapForPatch (renderOperatorId (mutantOperator record)) (mutantVariant record) original replacement]]
            <> [replayCommandUnder settings options mutant]
      where
        pathText = inertText EscapeLineFeeds
        site = mutantSpan record
        mutant = mutantRecordId path record
        identifier = renderMutantId mutant
        suites = maybe [] Map.keys (Map.lookup mutant reach)
        execution
            | status == Equivalent = "Test execution skipped by proof of equivalence."
            | status == Ignored, Just reason <- Map.lookup mutant reasons = "Test execution skipped by ignore directive: " <> safe reason
            | null suites = "Reached by: none"
            | otherwise = "Reached by: " <> Text.intercalate ", " (map safe suites)
        exampleLines swap = case mutantBoundaryOperand record of
            Just operand
                | usesComparisonOperand (renderOperatorId (mutantOperator record)) ->
                    let comparison sign = safe operand <> " " <> sign <> " " <> safe operand
                     in ["GHCi boundary (original, mutant):", "(" <> comparison (swapOriginal swap) <> ", " <> comparison (swapReplacement swap) <> ")"]
            _ -> ["Generic GHCi operator example (original, mutant):", swapExample swap]
        original = mutantOriginal record
        replacement = mutantReplacement record
        (before, after) = fromMaybe (original, replacement) $ do
            source <- Map.lookup path sources
            (prefix, suffix) <- spanContext source site
            covered <- spanText source site
            if covered == original then Just (prefix <> original <> suffix, prefix <> replacement <> suffix) else Nothing

{- | The last line of a campaign's report: each status's nonzero count beside the status, in the order of the statuses.
A selection without mutants gives @0 mutants selected@ instead.
-}
summaryLine :: Summary -> Text
summaryLine summary = "infector: " <> if null counts then "0 mutants selected" else Text.intercalate ", " counts
  where
    counts :: [Text]
    counts = [Text.pack (show count) <> " " <> renderMutantStatus status | status <- [minBound .. maxBound], let count = summaryCount status summary, count > 0]

-- | What a campaign has reached while it runs, which a line on standard error names before the terminal report.
type CampaignProgress :: Type
data CampaignProgress
    = {- | The campaign names no plugin registration, so it provisions the bundled plugin next.
      The provision builds the plugin, which can take minutes, unless its cache already holds the build.
      -}
      ProvisioningPlugin
    | -- | Cabal's test command succeeded, and the campaign reads the build's mutants.
      CheckingMutants
    | -- | The two baseline passes of this many suites start.
      RunningBaselines Int
    | -- | The suite with this id, the longer of its two baselines, and the deadline of its runs with an active mutant.
      BaselineMeasured Text Nanoseconds Microseconds
    | -- | The suite with this id, whose larger baseline wrote these bytes to its two output files together, which is more than the output cap.
      BaselineBeyondOutputLimit Text Integer
    | -- | The selected mutants that the campaign measures, those that no suite reached, and those proved equivalent.
      MutantsSelected Int Int Int
    | {- | The measured mutant at this position of this many, its status, its file and span, its id, and the time of its runs.
      The time covers this process's runs alone, from before the first of them to the mutant's decision.
      -}
      MutantMeasured Int Int MutantStatus SourcePath SourceSpan MutantId Nanoseconds
    | -- | The journal at this path, which the campaign couldn't read, so the campaign takes none of its records.
      JournalUnreadable FilePath
    | -- | The inputs in which the campaign differs from the journal's newest record, in the order of the inputs.
      InputsChanged [CampaignInput]
    | {- | The suites whose executables differ from those that the journal's records with the campaign's inputs name, and then the suites whose executables the campaign couldn't read.
      The journal takes and gives no record of a run of a suite of the second kind.
      -}
      SuitesChanged [Text] [Text]
    | -- | The measured mutants that the journal's records decide without a run, of this many measured mutants.
      JournalDecided Int Int
    | -- | The number of suites in the interference check and the limit on simultaneous runs.
      CheckingInterference Int Int
    | -- | The suite with this ID failed or timed out during the interference check.
      RunsAlone Text
    | -- | A directive of this file at this span with this reason matches no edit.
      StaleDirective SourcePath SourceSpan Text
    | -- | The counts of 'MutantsSelected' and then the selected mutants that directives ignore.
      MutantsSelectedWithIgnored Int Int Int Int
    deriving stock (Eq, Show)

{- | The line that names the progress, which starts with @infector: @.
A count of one names its noun in the singular, and a path or a suite id goes through @inertText@ with its line feeds escaped.
The count of selected mutants is the sum of the counts, since the campaign measures each selected mutant, finds it unreached, ignores it, or proves it equivalent.
The measured count always appears, and each other count appears only when it's more than zero, beside the status that @renderMutantStatus@ gives.
A stale directive's reason goes through @inertText@ as well.
A time renders in seconds with one decimal and a space before the unit, rounded half up, and a negative time renders as @0.0 s@.
-}
progressLine :: CampaignProgress -> Text
progressLine progress =
    "infector: " <> case progress of
        ProvisioningPlugin -> "building the bundled plugin, or reusing its cached build"
        CheckingMutants -> "checking the build's mutants"
        RunningBaselines suites -> "running " <> counted suites "suite" <> " twice without a mutation"
        BaselineMeasured suite elapsed deadline -> "baseline " <> inert suite <> " " <> seconds elapsed <> ", deadline " <> seconds (inNanoseconds deadline)
        BaselineBeyondOutputLimit suite written ->
            "baseline " <> inert suite <> " wrote " <> bytes written <> ", beyond the output cap of " <> bytes outputLimitBytes <> ", so its later runs can end as " <> renderMutantStatus OutputLimit
        MutantsSelected measured unreached equivalent -> selection measured unreached equivalent 0
        MutantsSelectedWithIgnored measured unreached equivalent ignored -> selection measured unreached equivalent ignored
        MutantMeasured position total status path site mutant elapsed ->
            "[" <> number position <> "/" <> number total <> "] " <> renderMutantStatus status <> " " <> inert (renderSourcePath path) <> ":" <> number (spanStartLine site) <> ":" <> number (spanStartColumn site) <> " " <> renderMutantId mutant <> " " <> seconds elapsed
        JournalUnreadable path -> "can't read the journal " <> inertText EscapeLineFeeds path <> ", so this campaign takes none of its records"
        InputsChanged inputs -> "these inputs changed since the journal: " <> Text.intercalate ", " (map inputName inputs)
        SuitesChanged changed unreadable ->
            let named :: [(Text, Text)]
                named = Map.toAscList (Map.fromList ([(suite, "") | suite <- changed] <> [(suite, " (can't be read)") | suite <- unreadable]))
             in (if length named == 1 then "the executable of " else "the executables of ")
                    <> counted (length named) "suite"
                    <> " changed since the journal"
                    <> (if null unreadable then "" else " or can't be read")
                    <> ": "
                    <> Text.intercalate ", " [inert suite <> remark | (suite, remark) <- named]
        JournalDecided decided measured -> "the journal decides " <> number decided <> " of the " <> counted measured "mutant" <> " to measure"
        CheckingInterference suites limit -> "checking " <> counted suites "suite" <> " for interference with up to " <> counted limit "run" <> " at once"
        RunsAlone suite -> "running " <> inert suite <> " alone after a failed interference check"
        StaleDirective path site reason -> "stale ignore directive at " <> inert (renderSourcePath path) <> ":" <> number (spanStartLine site) <> ":" <> number (spanStartColumn site) <> ": " <> inert reason
  where
    selection :: Int -> Int -> Int -> Int -> Text
    selection measured unreached equivalent ignored =
        counted (measured + unreached + equivalent + ignored) "mutant"
            <> " selected: "
            <> Text.intercalate ", " ((number measured <> " to measure") : [number count <> " " <> renderMutantStatus status | (count, status) <- [(unreached, NotReached), (ignored, Ignored), (equivalent, Equivalent)], count > 0])

    counted :: Int -> Text -> Text
    counted count noun = number count <> " " <> noun <> if count == 1 then "" else "s"

    number :: Int -> Text
    number = Text.pack . show

    bytes :: Integer -> Text
    bytes count = Text.pack (show count) <> " bytes"

    inert :: Text -> Text
    inert = inertText EscapeLineFeeds . Text.unpack

    seconds :: Nanoseconds -> Text
    seconds time = Text.pack (show (tenths `div` 10) <> "." <> show (tenths `mod` 10) <> " s")
      where
        tenths = (max 0 (nanosecondsCount time) + 50000000) `div` 100000000

diagnosticLabel :: MutantStatus -> Maybe Text
diagnosticLabel status = case status of
    Killed -> Just "Killed by: "
    Timeout -> Just "Timed out in: "
    OutputLimit -> Just "Output limit in: "
    NotActivated -> Just "Activation not observed in: "
    Survived -> Nothing
    NotReached -> Nothing
    Ignored -> Nothing
    Equivalent -> Nothing
    Duplicate -> Nothing
    Pending -> Nothing

{- | The report as UTF-8 JSON in the format of @renderJson@.

The output is one object with the keys @format@, @format-number@, @baseline@, @suites@, @summary@, and @files@, in that order.
The value of @format@ is @infector-report@, and the value of @format-number@ is the one that 'formatNumber' gives.

The array @suites@ holds the suites in the ascending order of their ids.
Each suite has @id@, @executable@, @working-directory@, @cabal-environment@, @cabal-search-paths@, and @cabal-removed@, in that order.
The three members of the environment split the suite's changed variables by their change.
The object @cabal-environment@ maps the name of each variable with @SetTo@ to its value, and it's @{}@ when there's none.
The object @cabal-search-paths@ maps the name of each variable with @ComposedOf@ to the array of its items, and it's @{}@ when there's none.
An item is an object whose @kind@ is @added@ beside the text @segment@, @inherited-segment@ beside the number @index@, or @inherited-value@ alone.
The array @cabal-removed@ holds the name of each variable with @Removed@, and it's @[]@ when there's none.
Each variable has one change, so a name never appears in two of the three members, and the report never holds the value of a removed variable.
Names follow their ascending order in both objects and in the array.

The object @summary@ counts each status, including @equivalent@.
It counts @duplicate@ and @pending@ only when the report holds a mutant with that status.
The score numerator counts kills and the denominator counts killed, surviving, and unreached mutants.
The @exit-code@ member gives the outcome of the command.
The encoder counts the listed mutants and derives the default exit status from the counts.
An interruption, a rejected request, or an explicit score threshold supplies the exit status instead.

The array @files@ holds the files in the ascending order of their paths, and a file without mutants stays with an empty array.
Each file has @path@ and @mutants@.
The mutants follow the order of a manifest's mutants, and each one has the members of its id and key fields and then @status@.
The encoder writes each element of a file's list, so the caller gives each mutant once.

Ids, names, and paths compare by code point.
A path of the file system becomes text character by character, and a path that isn't valid Unicode is later work.
-}
encodeReport :: Report -> ByteString
encodeReport = encodeReportWithRuns Map.empty

-- | Include the verdict of each suite that actually ran the mutant.
encodeReportWithRuns :: Map MutantId (Map Text MutantStatus) -> Report -> ByteString
encodeReportWithRuns = encodeReportWithRejections Nothing Map.empty

-- | Encode rejected candidates and per-suite verdicts, using the supplied exit status when the campaign stopped early.
encodeReportWithRejections :: Maybe ExitStatus -> Map SourcePath [RejectedCandidate] -> Map MutantId (Map Text MutantStatus) -> Report -> ByteString
encodeReportWithRejections = encodeReportWithSources Map.empty

-- | Include the source snapshot used to verify each manifest.
encodeReportWithSources :: Map SourcePath SourceText -> Maybe ExitStatus -> Map SourcePath [RejectedCandidate] -> Map MutantId (Map Text MutantStatus) -> Report -> ByteString
encodeReportWithSources = encodeReportWithBaseline BaselinePassed

-- | Whether the campaign completed both baseline runs for each suite.
type BaselineStatus :: Type
data BaselineStatus = BaselinePassed | BaselineNotRun

-- | Encode the selected mutants and the baseline observed by the campaign.
encodeReportWithBaseline :: BaselineStatus -> Map SourcePath SourceText -> Maybe ExitStatus -> Map SourcePath [RejectedCandidate] -> Map MutantId (Map Text MutantStatus) -> Report -> ByteString
encodeReportWithBaseline = encodeReportWithDuplicates Map.empty

-- | Link unexecuted IDs to the measured representative in format 3.
encodeReportWithDuplicates :: Map MutantId MutantId -> BaselineStatus -> Map SourcePath SourceText -> Maybe ExitStatus -> Map SourcePath [RejectedCandidate] -> Map MutantId (Map Text MutantStatus) -> Report -> ByteString
encodeReportWithDuplicates duplicates = encodeReportWithAnnotations (ReportAnnotations duplicates Map.empty Map.empty)

-- | What a campaign knows about its mutants and files beyond their statuses.
type ReportAnnotations :: Type
data ReportAnnotations = ReportAnnotations
    { annotatedDuplicates :: Map MutantId MutantId
    -- ^ The measured representative of each skipped duplicate.
    , annotatedIgnoreReasons :: Map MutantId Text
    -- ^ The reasons of the directives that ignore each mutant.
    , annotatedStaleDirectives :: Map SourcePath [IgnoreDirective]
    -- ^ The directives of each file that match no edit.
    }
    deriving stock (Show)

{- | Write an @ignore-reason@ for each ignored mutant with a reason and the @stale-directives@ of each listed file that has them.
Either member raises the format number to 5.
-}
encodeReportWithAnnotations :: ReportAnnotations -> BaselineStatus -> Map SourcePath SourceText -> Maybe ExitStatus -> Map SourcePath [RejectedCandidate] -> Map MutantId (Map Text MutantStatus) -> Report -> ByteString
encodeReportWithAnnotations annotations baseline sources failure rejected runs report =
    renderJson $
        JsonObject
            [ ("format", JsonString "infector-report")
            , ("format-number", JsonNumber (formatNumber annotations report))
            , ("baseline", JsonString (case baseline of BaselinePassed -> "passed"; BaselineNotRun -> "not-run"))
            , ("suites", JsonArray [suiteJson suiteId suite | (suiteId, suite) <- Map.toAscList (reportSuites report)])
            , ("summary", summaryJson failure (foldMap (map reportedStatus) (reportFiles report)))
            , ("files", JsonArray [fileJson annotations (Map.lookup path sources) runs path mutants (Map.findWithDefault [] path rejected) | (path, mutants) <- Map.toAscList (reportFiles report)])
            ]

{- | Use format 5 for an ignore reason or a stale directive.
Otherwise use 4 for a @pending@ mutant, 3 for a skipped duplicate, and 2 for other reports.
-}
formatNumber :: ReportAnnotations -> Report -> Int
formatNumber annotations report
    | any hasDirective files = 5
    | Pending `elem` map reportedStatus (concatMap snd files) = 4
    | Map.null (annotatedDuplicates annotations) = 2
    | otherwise = 3
  where
    files = Map.toAscList (reportFiles report)
    hasDirective :: (SourcePath, [ReportedMutant]) -> Bool
    hasDirective (path, mutants) =
        not (null (staleDirectives annotations path))
            || (not (Map.null (annotatedIgnoreReasons annotations)) && any (isJust . ignoreReason annotations path) mutants)

-- | The reason of an ignored mutant, which no other status has.
ignoreReason :: ReportAnnotations -> SourcePath -> ReportedMutant -> Maybe Text
ignoreReason annotations path (ReportedMutant record status)
    | status == Ignored = Map.lookup (mutantRecordId path record) (annotatedIgnoreReasons annotations)
    | otherwise = Nothing

-- | The stale directives of a file in source order.
staleDirectives :: ReportAnnotations -> SourcePath -> [IgnoreDirective]
staleDirectives annotations path = sortOn (\directive -> (directiveSpan directive, directiveReason directive)) (Map.findWithDefault [] path (annotatedStaleDirectives annotations))

-- | A suite with its id, how to run it outside cabal, and its changed variables split by their change.
suiteJson :: Text -> SuiteRecord -> Json
suiteJson suiteId suite =
    JsonObject
        [ ("id", JsonString suiteId)
        , ("executable", JsonString (Text.pack (suiteExecutable suite)))
        , ("working-directory", JsonString (Text.pack (suiteWorkingDirectory suite)))
        , ("cabal-environment", JsonObject [(name, JsonString value) | (name, SetTo value) <- changes])
        , ("cabal-search-paths", JsonObject [(name, compositionJson items) | (name, ComposedOf items) <- changes])
        , ("cabal-removed", JsonArray [JsonString name | (name, Removed) <- changes])
        ]
  where
    changes :: [(Text, VariableChange)]
    changes = Map.toAscList (suiteEnvironment suite)

-- | A file with its mutants in the order of a manifest's mutants.
fileJson :: ReportAnnotations -> Maybe SourceText -> Map MutantId (Map Text MutantStatus) -> SourcePath -> [ReportedMutant] -> [RejectedCandidate] -> Json
fileJson annotations source runs path mutants rejected =
    JsonObject $
        [ ("path", JsonString (renderSourcePath path))
        , ("mutants", JsonArray (map (mutantJson annotations runs path) (sortOn (mutantOrder . reportedRecord) mutants)))
        , ("rejected", JsonArray (map (reportedCandidateJson path) rejected))
        ]
            <> foldMap (\text -> [("source", JsonString (sourceContents text))]) source
            <> [("stale-directives", JsonArray (map (JsonObject . directiveMembers) stale)) | not (null stale)]
  where
    stale = staleDirectives annotations path

-- | A mutant with the members of its id and key fields, which a manifest writes the same way, and then its status.
mutantJson :: ReportAnnotations -> Map MutantId (Map Text MutantStatus) -> SourcePath -> ReportedMutant -> Json
mutantJson annotations runs path reported@(ReportedMutant record status) =
    JsonObject $
        mutantKeyMembers path record
            <> [("status", JsonString (renderMutantStatus status))]
            <> [("duplicate-of", JsonString (renderMutantId peer)) | status == Duplicate, Just peer <- [Map.lookup (mutantRecordId path record) (annotatedDuplicates annotations)]]
            <> [("runs", JsonObject [(suite, JsonString (renderMutantStatus verdict)) | (suite, verdict) <- Map.toAscList suites]) | not (Map.null suites)]
            <> [("ignore-reason", JsonString reason) | Just reason <- [ignoreReason annotations path reported]]
  where
    suites = Map.findWithDefault Map.empty (mutantRecordId path record) runs

-- | Encode Stryker schema version 2 with the snapshot and identities used by the native report.
encodeStrykerReport :: Map SourcePath SourceText -> Report -> Either SourcePath ByteString
encodeStrykerReport = encodeStrykerWithDuplicates Map.empty

-- | Include the representative in the Stryker reason for each skipped duplicate.
encodeStrykerWithDuplicates :: Map MutantId MutantId -> Map SourcePath SourceText -> Report -> Either SourcePath ByteString
encodeStrykerWithDuplicates duplicates = encodeStrykerWithAnnotations (ReportAnnotations duplicates Map.empty Map.empty)

-- | Give each ignored mutant its native ignore reason as the Stryker reason, without stale directives.
encodeStrykerWithAnnotations :: ReportAnnotations -> Map SourcePath SourceText -> Report -> Either SourcePath ByteString
encodeStrykerWithAnnotations annotations sources report = do
    files <- traverse file (Map.toAscList (reportFiles report))
    pure . renderJson $ JsonObject [("schemaVersion", JsonString "2"), ("thresholds", JsonObject [("low", JsonNumber 60), ("high", JsonNumber 80)]), ("files", JsonObject files)]
  where
    file (path, mutants) = do
        source <- maybe (Left path) Right (Map.lookup path sources)
        entries <- traverse (entry path source) (sortOn (mutantOrder . reportedRecord) mutants)
        pure (renderSourcePath path, JsonObject [("language", JsonString "haskell"), ("source", JsonString (sourceContents source)), ("mutants", JsonArray entries)])
    entry path source reported@(ReportedMutant record status)
        | spanText source site == Just (mutantOriginal record)
        , Just (start, end) <- spanUtf16Columns source site =
            Right . JsonObject $
                [ ("id", JsonString (renderMutantId (mutantRecordId path record)))
                , ("mutatorName", JsonString (renderOperatorId (mutantOperator record)))
                , ("replacement", JsonString (mutantReplacement record))
                , ("location", JsonObject [("start", position (spanStartLine site) start), ("end", position (spanEndLine site) end)])
                , ("status", JsonString label)
                ]
                    <> [("statusReason", JsonString value) | Just value <- [reason]]
        | otherwise = Left path
      where
        site = mutantSpan record
        runtimeError :: (Text, Maybe Text)
        runtimeError = ("RuntimeError", Just (renderMutantStatus status))
        (label, reason) = case status of
            Killed -> ("Killed", Nothing)
            Survived -> ("Survived", Nothing)
            NotReached -> ("NoCoverage", Nothing)
            Ignored -> ("Ignored", ignoreReason annotations path reported)
            Equivalent -> ("Ignored", Just (renderMutantStatus status))
            Duplicate -> ("Ignored", ("Duplicate of " <>) . renderMutantId <$> Map.lookup (mutantRecordId path record) (annotatedDuplicates annotations))
            Pending -> ("Pending", Nothing)
            NotActivated -> runtimeError
            Timeout -> runtimeError
            OutputLimit -> runtimeError
    position line column = JsonObject [("line", JsonNumber line), ("column", JsonNumber column)]

-- | Count the observed outcomes and report the command's exit status.
summaryJson :: Maybe ExitStatus -> [MutantStatus] -> Json
summaryJson failure statuses =
    JsonObject $
        [(renderMutantStatus status, JsonNumber (summaryCount status summary)) | status <- [minBound .. maxBound], status `notElem` [Duplicate, Pending] || summaryCount status summary > 0]
            <> [("score", JsonObject [("numerator", JsonNumber killed), ("denominator", JsonNumber counted)])]
            <> [("exit-code", JsonNumber (exitStatusCode (fromMaybe (completedExitStatus summary) failure)))]
  where
    (killed, counted) = summaryScore summary
    summary :: Summary
    summary = summarize statuses
