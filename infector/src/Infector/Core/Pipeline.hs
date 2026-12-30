{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

{- | The decisions that the adapter of @infector run@ would otherwise make on its own, each a pure function.
The adapter only reads, writes, and starts processes, and these functions decide what it reads and writes and what the output of a process says.
-}
module Infector.Core.Pipeline (
    CaptureEntries (..),
    captureEntries,
    cabalRequest,
    currentHashes,
    reportedFiles,
    RunOutcome (UsageFailed, HelpRequested, CampaignStopped, CampaignCompleted, CampaignInterrupted),
    campaignCompletedWith,
    InterruptionPoint (..),
    outcomeExit,
    interpretedExit,
    outcomeAfterProjectLock,
    projectLockWaitLine,
    outputBytes,
    standardErrorBytes,
    relayedErrorLimit,
    relayedError,
    unexpectedFailureExit,
    markerLine,
    protocolPath,
    saltOfAnswer,
    bundledPluginAbi,
    readableFile,
    writtenFile,
    newRunDirectory,
    startedSuite,
    protocolSession,
    campaignEnvironment,
    campaignPlan,
    campaignBuildPlan,
    usableManifest,
    reportTargets,
    reportRequests,
    MalformedHunkHeader (..),
    changedRanges,
    untrackedRanges,
    namedCommit,
    CompilerSettings (..),
    PluginLibraryFailure (..),
    renderPluginLibraryFailure,
    compilerSettings,
    OperatingSystem (..),
    candidateLibraries,
    reportedCompiler,
    bundledPluginUnit,
) where

import Control.Monad (guard)
import Data.Aeson (Value, eitherDecodeStrict, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Bits (toIntegralSized, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight)
import Data.Kind (Type)
import Data.List (isPrefixOf, isSuffixOf, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Distribution.InstalledPackageInfo (hsLibraries, installedUnitId, libraryDynDirs, parseInstalledPackageInfo)
import Distribution.Parsec (simpleParsec)
import Distribution.Pretty (prettyShow)
import Distribution.Types.UnitId (unUnitId)
import Distribution.Types.Version (Version)
import Infector.Core.BuildPlan (BuildPlan (planCompilerId, planUnits), ComponentName (LibraryComponent), LocalTestSuite, PlanComponent (componentName), PlanUnit (unitComponents, unitId, unitPackageName, unitStyle), UnitId (UnitId), decodeBuildPlan, localTestSuites)
import Infector.Core.CabalInvocation (
    CabalTestRequest (
        CabalTestRequest,
        requestBuildDirectory,
        requestExtraArguments,
        requestPluginPackageDb,
        requestPluginUnitId,
        requestSessionFile,
        requestTestWrapper
    ),
 )
import Infector.Core.CampaignFailure (
    CampaignFailure (
        EnvironmentWithoutVariables,
        MutantWithoutStatus,
        PathNotAbsolute,
        PathNotUnicode,
        PluginProvisionFailed,
        RefusedSession,
        RunDirectoryExists,
        SuiteDidNotStart,
        UndecodablePlan,
        UnexpectedCaptureEntry,
        UnreadableFile,
        UnservedToolchain,
        UnusableRandomBytes,
        UnwritableFile
    ),
    campaignExitStatus,
    renderCampaignFailure,
 )
import Infector.Core.CampaignProgram (GitCommit (GitCommit), ProjectCompiler (ProjectCompiler))
import Infector.Core.CaptureProtocol (CabalEnvironmentFailure (SnapshotWithoutVariables), Salt, Snapshot, cabalEnvironment, saltFromBytes)
import Infector.Core.CaptureWrapper (unnamedFailureMarker)
import Infector.Core.CommandLine (JournalUse (DiscardJournal, ReuseJournal), MinimumScore, PluginLocation (PluginLocation), ReportRequest (reportDestination), UsageError, renderMinimumScore, renderUsageError, usageText)
import Infector.Core.EnvironmentChange (unicodeText)
import Infector.Core.ExitStatus (ExitStatus (GatePassed, InfrastructureError, Interrupted, UsageError), ScoreComparison (FallsBelowMinimum, MeetsMinimum, NoScoreData), compareScore, completedExitStatus, scoredExitStatus)
import Infector.Core.InertText (LineFeeds (EscapeLineFeeds), inertText)
import Infector.Core.Interruption (InterruptingSignal, Waited, signalName, waited)
import Infector.Core.ManifestFile (decodeManifest)
import Infector.Core.Report (summaryLine)
import Infector.Core.Result (MutantStatus (Pending), Summary, summaryCount, summaryScore)
import Infector.Core.Toolchain (Toolchain (Toolchain, toolchainCompiler), servedToolchains, servesToolchain)
import Infector.Core.Workspace (buildDirectory, pathIn, projectPath, reportPath, sessionFilePath)
import Infector.Protocol.Digest (Digest, parseDigest)
import Infector.Protocol.Manifest (Manifest, MutantRecord)
import Infector.Protocol.MutantIdentity (MutantId, SourcePath)
import Infector.Protocol.Path (AbsolutePath, parseAbsolutePath)
import Infector.Protocol.Session (Session, SessionDigest, mutableSourcePath, session)
import Text.Read (readMaybe)

-- | The entries of a run's capture directory, each kind in ascending order of the names.
type CaptureEntries :: Type
data CaptureEntries = CaptureEntries
    { captureFileNames :: [FilePath]
    -- ^ The capture files, each named by 16 lowercase hexadecimal digits and @.json@.
    , failureMarkerNames :: [FilePath]
    -- ^ The failure markers, each named by 16 lowercase hexadecimal digits and @.failure@ or by the fixed name of a marker without an executable.
    }
    deriving stock (Eq, Show)

{- | The capture files and the failure markers among the names in a run's capture directory.
The directory is fresh and only wrappers write there, so every other name fails with @UnexpectedCaptureEntry@.
That covers a wrapper's leftover temporary file and a name in uppercase digits, and the failure names the first such name in ascending order.
-}
captureEntries :: [FilePath] -> Either CampaignFailure CaptureEntries
captureEntries names = case sort [name | name <- names, not (isCapture name || isMarker name)] of
    stray : _ -> Left (UnexpectedCaptureEntry stray)
    [] -> Right (CaptureEntries (sort (filter isCapture names)) (sort (filter isMarker names)))
  where
    isCapture :: FilePath -> Bool
    isCapture = digitsBefore ".json"

    isMarker :: FilePath -> Bool
    isMarker name = name == unnamedFailureMarker || digitsBefore ".failure" name

    -- Whether a name is 16 lowercase hexadecimal digits followed by this suffix.
    digitsBefore :: Text -> FilePath -> Bool
    digitsBefore suffix name = maybe False (isRight . parseDigest) (Text.stripSuffix suffix (Text.pack name))

{- | The one invocation of cabal, given the run options, the project root, the session digest, and the path of the infector executable.
The workspace provides the build directory and session file, and the executable serves as the test wrapper.
The working directory is the project root even when a parent has a Cabal project.
-}
cabalRequest :: PluginLocation -> FilePath -> SessionDigest -> FilePath -> CabalTestRequest
cabalRequest (PluginLocation database unit) root digest executable =
    CabalTestRequest
        { requestBuildDirectory = buildDirectory root
        , requestPluginPackageDb = projectPath root database
        , requestPluginUnitId = unit
        , requestSessionFile = sessionFilePath root digest
        , requestTestWrapper = executable
        , requestExtraArguments = ["--project-dir=."]
        }

{- | The current hash of each mutable file by its source path, which @campaignMutants@ takes.
It takes the session and the digest of each file's bytes by the file's absolute path.
A mutable file without a digest has no entry, and a digest of a path that isn't mutable stays out.
-}
currentHashes :: Session -> Map AbsolutePath Digest -> Map SourcePath Digest
currentHashes campaignSession digests = Map.fromList [(source, digest) | (path, digest) <- Map.toList digests, Just source <- [mutableSourcePath campaignSession path]]

{- | Each mutable file's mutants with their statuses, the input of the report, given the campaign's mutants and the mutant phase's statuses.
Every file stays, a file without mutants included, and each file's mutants follow the ascending order of their ids.
A mutant without a status fails with @MutantWithoutStatus@, which names the first such mutant in ascending order of the ids.
A status of an id that isn't a mutant of the campaign stays out.
-}
reportedFiles :: Map SourcePath (Map MutantId MutantRecord) -> Map MutantId MutantStatus -> Either CampaignFailure (Map SourcePath [(MutantRecord, MutantStatus)])
reportedFiles mutants statuses = case Set.lookupMin (Set.unions (map Map.keysSet (Map.elems mutants)) `Set.difference` Map.keysSet statuses) of
    Just mutant -> Left (MutantWithoutStatus mutant)
    Nothing -> Right (Map.map withStatuses mutants)
  where
    withStatuses :: Map MutantId MutantRecord -> [(MutantRecord, MutantStatus)]
    withStatuses file = Map.elems (Map.intersectionWith (,) file statuses)

-- | How a run of @infector@ ended.
type RunOutcome :: Type
data RunOutcome
    = -- | The command line was wrong.
      UsageFailed UsageError
    | HelpRequested
    | -- | The campaign stopped with this failure before it had results.
      CampaignStopped CampaignFailure
    | -- | The counts, terminal report, and optional threshold of a completed campaign.
      CompletedWithGate Summary [Text] (Maybe MinimumScore)
    | -- | This signal interrupted the campaign at this point.
      CampaignInterrupted InterruptingSignal InterruptionPoint
    deriving stock (Eq, Show)

-- | Match any completed campaign or construct one with the default gate.
pattern CampaignCompleted :: Summary -> [Text] -> RunOutcome
pattern CampaignCompleted summary lines' <- CompletedWithGate summary lines' _
  where
    CampaignCompleted summary lines' = CompletedWithGate summary lines' Nothing

{-# COMPLETE UsageFailed, HelpRequested, CampaignStopped, CampaignCompleted, CampaignInterrupted #-}

-- | Construct a completed campaign with an optional score threshold.
campaignCompletedWith :: Maybe MinimumScore -> Summary -> [Text] -> RunOutcome
campaignCompletedWith threshold summary lines' = CompletedWithGate summary lines' threshold

-- | Where a signal interrupted a campaign.
type InterruptionPoint :: Type
data InterruptionPoint
    = -- | Before the first run of a mutant, so the campaign wrote no report.
      BeforeMutantRuns
    | {- | Among the runs of the mutants of a campaign that used the journal this way.
      The counts of every selected mutant's status, @pending@ included, and the number of mutants to measure follow.
      The campaign wrote each requested report with these statuses.
      -}
      DuringMutantRuns JournalUse Summary Int
    deriving stock (Eq, Show)

{- | The output lines and exit status of the requested command.
Requested help goes to standard output and succeeds.
A usage error gives its line, then the lines of the usage text, and @UsageError@.
A campaign failure gives the lines of its rendering and its own exit status.
A completed campaign gives its terminal report and the status derived from its counts.
An explicit threshold adds one line and selects 'scoredExitStatus'.
-}
outcomeExit :: RunOutcome -> ([Text], ExitStatus)
outcomeExit outcome = case outcome of
    HelpRequested -> (Text.lines usageText, GatePassed)
    UsageFailed failure -> (renderUsageError failure : Text.lines usageText, UsageError)
    CampaignStopped failure -> (Text.lines (renderCampaignFailure failure), campaignExitStatus failure)
    CompletedWithGate summary lines' Nothing -> (lines', completedExitStatus summary)
    CompletedWithGate summary lines' (Just threshold) -> (lines' <> [scoreLine threshold summary], scoredExitStatus threshold summary)
    CampaignInterrupted signal point -> (interruptedLines signal point, Interrupted signal)

-- | Compare the exact counts with the threshold as entered.
scoreLine :: MinimumScore -> Summary -> Text
scoreLine threshold summary = "infector: score " <> number kills <> "/" <> number counted <> " " <> comparison <> " the minimum of " <> renderMinimumScore threshold <> "%"
  where
    (kills, counted) = summaryScore summary

    comparison :: Text
    comparison = case compareScore threshold summary of
        MeetsMinimum -> "meets"
        FallsBelowMinimum -> "falls below"
        NoScoreData -> "has no data for"

    number :: Int -> Text
    number = Text.pack . show

{- | The lines of an interrupted campaign, which name the signal.
Among the mutant runs, the counts of the statuses come first, and the last line names the mutants left to measure, which are the @pending@ ones.
It also names the command that continues from the journal, which is the same command without @--fresh@ for a campaign that discarded the journal.
-}
interruptedLines :: InterruptingSignal -> InterruptionPoint -> [Text]
interruptedLines signal point = case point of
    BeforeMutantRuns -> [interrupted <> " before the first mutant ran"]
    DuringMutantRuns journal summary measured ->
        [ summaryLine summary
        , interrupted <> " with " <> number (summaryCount Pending summary) <> " of the " <> number measured <> (if measured == 1 then " mutant" else " mutants") <> " to measure left, and " <> continuing journal <> " continues from the journal"
        ]
  where
    continuing :: JournalUse -> Text
    continuing journal = case journal of
        ReuseJournal -> "the same command"
        DiscardJournal -> "the same command without --fresh"

    interrupted :: Text
    interrupted = "infector: interrupted by " <> signalName signal

    number :: Int -> Text
    number = Text.pack . show

{- | The lines and the status of a run from the interpreter's result: the program's outcome, or the fixed line of a request that the interpreter couldn't answer.
Such a line stands alone and gives @InfrastructureError@, the status 5.
An outcome gives what 'outcomeExit' gives.
-}
interpretedExit :: Either Text RunOutcome -> ([Text], ExitStatus)
interpretedExit result = case result of
    Left line -> ([line], InfrastructureError)
    Right outcome -> outcomeExit outcome

{- | The outcome of a program that ran while it held the project's lock.
A signal that interrupted the wait for the lock interrupted the campaign before its first mutant ran.
-}
outcomeAfterProjectLock :: Waited RunOutcome -> RunOutcome
outcomeAfterProjectLock = waited (`CampaignInterrupted` BeforeMutantRuns) id

-- | The line that the interpreter writes once when another campaign holds the project's lock, before it waits for the lock.
projectLockWaitLine :: Text
projectLockWaitLine = "infector: waiting for another campaign in this project to end"

-- | Encode each output line as UTF-8 followed by one line feed.
outputBytes :: [Text] -> ByteString
outputBytes outputLines = encodeUtf8 (foldMap (<> "\n") outputLines)

-- | Encode diagnostic lines for standard error.
standardErrorBytes :: [Text] -> ByteString
standardErrorBytes = outputBytes

-- | The most bytes of a failed helper's standard error that reach the user.
relayedErrorLimit :: Int
relayedErrorLimit = 4096

{- | The end of a failed helper's standard error as the user gets it, from all of that text or from its last bytes beyond the limit.
At most the last 'relayedErrorLimit' bytes stay.
A cut inside a line drops the rest of that line, so the end starts where a line starts.
Where the last line alone is longer than the limit, nothing would stay, so the end starts inside that line instead.
It then starts at a character of UTF-8, since up to three continuation bytes go from its start.
An end without a last line feed gets one, so infector's next line starts a line, and an empty text stays empty.
-}
relayedError :: ByteString -> ByteString
relayedError written
    | ByteString.null end || "\n" `ByteString.isSuffixOf` end = end
    | otherwise = end <> "\n"
  where
    (before, cut) = ByteString.splitAt (ByteString.length written - relayedErrorLimit) written
    afterCutLine = ByteString.drop 1 (ByteString.dropWhile (/= 10) cut)
    (cutCharacter, afterCutCharacter) = ByteString.splitAt 3 cut
    end
        | ByteString.null before || "\n" `ByteString.isSuffixOf` before = cut
        | ByteString.null afterCutLine = ByteString.dropWhile (\byte -> byte .&. 0xC0 == 0x80) cutCharacter <> afterCutCharacter
        | otherwise = afterCutLine

{- | The line and the status of a run that a synchronous exception ended outside the interpreter's answers.
The line never changes, so no text of the exception reaches the output, and the status is @InfrastructureError@, the status 5.
-}
unexpectedFailureExit :: ([Text], ExitStatus)
unexpectedFailureExit = (["infector: unexpected failure"], InfrastructureError)

{- | The line of a failure marker from the marker's bytes, as a campaign failure holds it.
The bytes decode as UTF-8, and each byte that isn't UTF-8 becomes the replacement character.
Only the text before the first line feed counts, and it then goes through @inertText@, so a corrupt marker can't steer a terminal.
-}
markerLine :: ByteString -> Text
markerLine bytes = inertText EscapeLineFeeds (Text.unpack (Text.takeWhile (/= '\n') (decodeUtf8Lenient bytes)))

{- | A path from an answer as the protocol takes it, the one place where the program turns such a path into text.
A path with a character that's no Unicode scalar value fails with @PathNotUnicode@, before any other rule, so nothing converts it lossily.
That character is a lone surrogate, which the file-system encoding gives for each byte that isn't UTF-8.
Otherwise a path that doesn't start with @/@ fails with @PathNotAbsolute@.
-}
protocolPath :: FilePath -> Either CampaignFailure AbsolutePath
protocolPath path = case unicodeText path of
    Nothing -> Left (PathNotUnicode path)
    Just text -> maybe (Left (PathNotAbsolute path)) Right (parseAbsolutePath text)

{- | The salt of the bytes that the request for 16 random bytes answered.
Another count than 16 fails with @UnusableRandomBytes@ and the count, so the program never improvises a salt.
-}
saltOfAnswer :: ByteString -> Either CampaignFailure Salt
saltOfAnswer bytes = maybe (Left (UnusableRandomBytes (ByteString.length bytes))) Right (saltFromBytes bytes)

{- | The tag of the binary interface under which the campaign builds and caches the bundled plugin.
A toolchain that the bundled plugin doesn't serve fails with @UnservedToolchain@ and that toolchain.
A served toolchain without a tag fails with @PluginProvisionFailed@, since the tag keys the plugin's cache.
-}
bundledPluginAbi :: ProjectCompiler -> Either CampaignFailure Text
bundledPluginAbi (ProjectCompiler _ toolchain abi)
    | not (servesToolchain servedToolchains toolchain) = Left (UnservedToolchain toolchain)
    | otherwise = maybe (Left (PluginProvisionFailed ("cabal path reported no binary interface tag for " <> toolchainCompiler toolchain))) Right abi

{- | The bytes of the file at this path, as the request for them answered.
A file that the interpreter can't read fails with @UnreadableFile@ and its path, so a file that vanished never looks like a module that the plugin skipped.
-}
readableFile :: FilePath -> Maybe ByteString -> Either CampaignFailure ByteString
readableFile path = maybe (Left (UnreadableFile path)) Right

-- | Whether the write of the file at this path worked, as its request answered, where a failed write fails with @UnwritableFile@ and the path.
writtenFile :: FilePath -> Bool -> Either CampaignFailure ()
writtenFile path written
    | written = Right ()
    | otherwise = Left (UnwritableFile path)

-- | Whether the run's directory at this path is new, as the request that made it answered, where an existing one fails with @RunDirectoryExists@ and the path.
newRunDirectory :: FilePath -> Bool -> Either CampaignFailure ()
newRunDirectory path new
    | new = Right ()
    | otherwise = Left (RunDirectoryExists path)

-- | How the run of the suite with this id and this executable ended, where a run that didn't start fails with @SuiteDidNotStart@, the suite, and the executable.
startedSuite :: Text -> FilePath -> Maybe ending -> Either CampaignFailure ending
startedSuite suite executable = maybe (Left (SuiteDidNotStart suite executable)) Right

-- | The session of the canonical project root and the canonical mutable files, where a session that the protocol refuses fails with @RefusedSession@ and the rejection.
protocolSession :: AbsolutePath -> Set AbsolutePath -> Either CampaignFailure Session
protocolSession root files = either (Left . RefusedSession) Right (session root files)

{- | The environment of the cabal process, given the separator, the salt, the capture directory, and the snapshot.
A snapshot without a variable apart from those of infector fails with @EnvironmentWithoutVariables@, since a capture then has nothing to compare with.
-}
campaignEnvironment :: Char -> Salt -> FilePath -> Snapshot -> Either CampaignFailure (Map String String)
campaignEnvironment separator salt directory snapshot = case cabalEnvironment separator salt directory snapshot of
    Left SnapshotWithoutVariables -> Left EnvironmentWithoutVariables
    Right environment -> Right environment

-- | The local test suites of the build plan at this path with these bytes, where a plan that doesn't decode fails with @UndecodablePlan@, the path, and the failure.
campaignPlan :: FilePath -> ByteString -> Either CampaignFailure [LocalTestSuite]
campaignPlan path = fmap localTestSuites . campaignBuildPlan path

-- | Decode a Cabal build plan and retain its file path in any diagnostic.
campaignBuildPlan :: FilePath -> ByteString -> Either CampaignFailure BuildPlan
campaignBuildPlan path = first (UndecodablePlan path) . decodeBuildPlan

{- | The manifest of a manifest file, as @campaignMutants@ takes it, given the bytes that the request for them answered.
A file that the interpreter can't read and bytes that don't decode both give nothing, so the decision names the file as one without a manifest.
-}
usableManifest :: Maybe ByteString -> Maybe Manifest
usableManifest bytes = bytes >>= either (const Nothing) Just . decodeManifest

{- | The files of the reports on the command line, given the project root, in the order of the command line without repeats.
Two targets that are one path after the join with the root give one write, such as @report.json@ and the root's own @report.json@ given absolute.
The rule compares paths and not files: @./a.json@ and @a.json@ stay two writes of the same bytes, and so do two paths through a symbolic link.
-}
reportTargets :: FilePath -> [ReportRequest] -> [FilePath]
reportTargets root reports = nubOrd (map reportDestination (reportRequests root reports))

-- | Resolve report paths from the project root and keep their requested formats.
reportRequests :: FilePath -> [ReportRequest] -> [ReportRequest]
reportRequests root reports = nubOrd [entry{reportDestination = reportPath root (reportDestination entry)} | entry <- reports]

-- | A hunk header that holds no two ranges of lines, as the patch wrote it.
type MalformedHunkHeader :: Type
newtype MalformedHunkHeader = MalformedHunkHeader String
    deriving stock (Eq, Show)

{- | The ranges of lines that a patch changed on the working tree side, each as its first and its last line, in the order of the patch.
The patch is what @git diff@ writes without color for one commit and the working tree, and each line that starts with two at signs and a space is a hunk header.
Git starts a line of file content with a plus sign, a minus sign, or a space and its note on a missing line feed with a backslash, so no content reads as a header.
A header holds a minus sign and a range, a plus sign and a range, and two more at signs.
After the closing pair of at signs, the header ends or continues with whitespace and optional text.
A range is its first line and, after a comma, its count of lines, where a missing count is one line.
A count of zero on the working tree side belongs to a hunk that only deletes lines, so it gives no range.
Any other header fails with that header, as does one whose number holds anything but ASCII digits and one with a first line, a count, or a last line beyond 'Int'.
A text without a header, such as an empty patch, gives no range.
-}
changedRanges :: String -> Either MalformedHunkHeader [(Int, Int)]
changedRanges patch = catMaybes <$> traverse changed (filter ("@@ " `isPrefixOf`) (lines patch))
  where
    changed :: String -> Either MalformedHunkHeader (Maybe (Int, Int))
    changed header = case words header of
        "@@" : ('-' : before) : ('+' : after) : "@@" : _ | Just _ <- linesOf before, Just range <- linesOf after -> Right range
        _ -> Left (MalformedHunkHeader header)

    linesOf :: String -> Maybe (Maybe (Int, Int))
    linesOf range = do
        let (start, afterStart) = break (== ',') range
        firstLine <- number start
        count <- if null afterStart then Just 1 else number (drop 1 afterStart)
        guard (count - 1 <= maxBound - firstLine)
        pure (if count == 0 then Nothing else Just (firstLine, firstLine + count - 1))

    number :: String -> Maybe Int
    number digits
        | all isDigit digits = readMaybe @Integer digits >>= toIntegralSized
        | otherwise = Nothing

{- | The ranges for a path listed by @git ls-files --others --exclude-standard@.
Git neither tracks nor ignores the file, and every line counts as a change.
An empty output gives nothing, and the file's patch then holds the ranges.
-}
untrackedRanges :: String -> Maybe [(Int, Int)]
untrackedRanges output
    | null output = Nothing
    | otherwise = Just [(1, maxBound)]

{- | The commit that @git rev-parse --verify@ prints on its one line.
An output without a line and one with a second line name no commit.
The one line stands as Git wrote it, and the function doesn't check that it holds an object name.
-}
namedCommit :: String -> Maybe GitCommit
namedCommit output = case lines output of
    [commit] -> Just (GitCommit commit)
    _ -> Nothing

-- | What the plugin's shared library takes from the settings of a compiler.
type CompilerSettings :: Type
data CompilerSettings = CompilerSettings
    { settingsLibraryDirectory :: FilePath
    , settingsVersion :: Text
    -- ^ The version of the compiler's project, such as @9.14.2@, as the names of shared libraries spell it.
    }
    deriving stock (Eq, Show)

-- | Why the plugin's registration leads to no shared library.
type PluginLibraryFailure :: Type
data PluginLibraryFailure
    = -- | The compiler failed, or its settings lack the library directory or a version.
      UnreportedSettings
    | -- | @ghc-pkg@ failed, or its output isn't the registration of this unit.
      UnreadableRegistration UnitId
    | -- | No shared library that the registration of this unit names exists.
      NoSharedLibrary UnitId
    deriving stock (Eq, Show)

-- | The detail of a failure as @PluginProvisionFailed@ holds it.
renderPluginLibraryFailure :: PluginLibraryFailure -> Text
renderPluginLibraryFailure failure = case failure of
    UnreportedSettings -> "the selected GHC did not report its library directory and version"
    UnreadableRegistration (UnitId unit) -> "cannot read the registration for unit " <> unit
    NoSharedLibrary (UnitId unit) -> "no shared library for registered unit " <> unit

{- | The settings that @ghc --info@ prints, a list of pairs of strings in the syntax of Haskell.
They come from the first entries @LibDir@ and @Project version@.
Another output than such a list, a list without one of the two entries, and a version that Cabal can't read fail with @UnreportedSettings@.
-}
compilerSettings :: String -> Either PluginLibraryFailure CompilerSettings
compilerSettings output = maybe (Left UnreportedSettings) Right $ do
    settings <- readMaybe @[(String, String)] output
    libraryDirectory <- lookup "LibDir" settings
    version <- lookup "Project version" settings >>= simpleParsec @Version
    pure (CompilerSettings libraryDirectory (Text.pack (prettyShow version)))

-- | The name of an operating system as @System.Info@ spells it, such as @darwin@.
type OperatingSystem :: Type
newtype OperatingSystem = OperatingSystem String
    deriving stock (Eq, Show)

{- | The files that may hold the shared library of this unit, from the registration that @ghc-pkg describe@ prints.
Each dynamic library directory of the registration gives one file for each of its libraries, both in the order of the registration.
A file's name holds the library and the compiler's version, and it ends in @.dylib@ on @darwin@ and in @.so@ on every other operating system.
An output that Cabal can't read as a registration and the registration of another unit fail with @UnreadableRegistration@.
A registration without a dynamic library directory or without a library gives no file.
-}
candidateLibraries :: OperatingSystem -> CompilerSettings -> UnitId -> String -> Either PluginLibraryFailure [FilePath]
candidateLibraries (OperatingSystem system) settings unit@(UnitId registered) description = case parseInstalledPackageInfo (encodeUtf8 (Text.pack description)) of
    Right (_, info)
        | unUnitId (installedUnitId info) == Text.unpack registered ->
            Right [directory `holding` ("lib" <> library <> suffix) | directory <- libraryDynDirs info, library <- hsLibraries info]
    _ -> Left (UnreadableRegistration unit)
  where
    suffix :: String
    suffix = "-ghc" <> Text.unpack (settingsVersion settings) <> (if system == "darwin" then ".dylib" else ".so")

    holding :: FilePath -> FilePath -> FilePath
    holding directory file
        | "/" `isSuffixOf` directory = directory <> file
        | otherwise = pathIn directory file

{- | The compiler that @cabal path --compiler-info --output-format=json@ prints.
The object must hold @cabal-version@ and the object @compiler@ with an @id@ and a @path@, each of them a string.
The member @abi-tag@ of @compiler@ is a string, and a missing one and a @null@ give no tag.
A text that isn't JSON, a missing member, and a member of another type fail with the message of the JSON reader.
-}
reportedCompiler :: String -> Either String ProjectCompiler
reportedCompiler answer = eitherDecodeStrict (encodeUtf8 (Text.pack answer)) >>= parseEither compilerInfo
  where
    compilerInfo :: Value -> Parser ProjectCompiler
    compilerInfo = withObject "cabal path" $ \info -> do
        compiler <- info .: "compiler"
        toolchain <- Toolchain <$> compiler .: "id" <*> info .: "cabal-version"
        ProjectCompiler <$> compiler .: "path" <*> pure toolchain <*> compiler .:? "abi-tag"

{- | The id of the compiler and the unit of the plugin's library from the plan of the bundled plugin's build.
The unit belongs to the package @infector-plugin@, has the style @local@, and holds the package's main library.
A plan that doesn't decode, a plan without such a unit, and a plan with more than one of them fail with one detail, as @PluginProvisionFailed@ holds it.
-}
bundledPluginUnit :: ByteString -> Either Text (Text, UnitId)
bundledPluginUnit bytes = case decodeBuildPlan bytes of
    Right plan
        | [unit] <- [unitId unit | unit <- planUnits plan, unitPackageName unit == "infector-plugin", unitStyle unit == Just "local", LibraryComponent `elem` map componentName (unitComponents unit)] ->
            Right (planCompilerId plan, unit)
    _ -> Left "the offline build plan did not identify one plugin library"
