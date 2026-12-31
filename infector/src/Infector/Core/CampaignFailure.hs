{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Every way a campaign can fail before it has results, as one closed type.
Each failure has an exit status and a rendering.
No constructor holds a value of the environment.
Constructors hold paths, suite ids, mutant ids, source paths, statuses, and the failures of other modules.
Seven of them hold text from the file system, which never comes from the environment.
'CaptureFailed' holds the lines of the wrapper's failure markers, which hold a code and at most a variable's name.
'UnreadablePackage' holds the messages of Cabal-syntax about the package description.
'ModuleInternalError' holds the plugin's detail from a manifest.
'UnknownTracedMutant' and 'ForeignTracedName' hold the name of a file in a trace directory.
'UnexpectedCaptureEntry' holds the name of a file in the capture directory.
'UndecodablePlan' holds the JSON parser's message about the build plan, which the rendering leaves out.
'UnservedToolchain' holds the compiler id and the version of cabal-install that @cabal path@ printed.
-}
module Infector.Core.CampaignFailure (
    CampaignFailure (..),
    campaignExitStatus,
    renderCampaignFailure,
) where

import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.BuildPlan (BuildPlanDecodeFailure)
import Infector.Core.CaptureFile (CaptureFileFailure)
import Infector.Core.CaptureProtocol (saltLength)
import Infector.Core.EnvironmentChange (ResolutionFailure)
import Infector.Core.ExitStatus (ExitStatus (BaselineFailed, BuildFailed, InfrastructureError, UsageError))
import Infector.Core.InertText (LineFeeds (EscapeLineFeeds, KeepLineFeeds), inertText)
import Infector.Core.MutableSources (DescriptionError (DescriptionError), PackageDescriptionFailure (IncompletePackageConfiguration, UnreadablePackageDescription))
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith, KilledBy))
import Infector.Core.Toolchain (Release (Release), ServedToolchains (ServedToolchains), Toolchain (Toolchain), renderRelease, servedToolchains)
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, renderMutantId, renderSourcePath)
import Infector.Protocol.Path (AbsolutePath, renderAbsolutePath)
import Infector.Protocol.Session (SessionRejection (FileWithoutSourcePath, UnrepresentablePath))

-- | Why a campaign stopped before it had results.
type CampaignFailure :: Type
data CampaignFailure
    = -- | The project root holds no regular file whose name ends in @.cabal@.
      MissingPackageDescription
    | PluginProvisionFailed Text
    | -- | The campaign needs the bundled plugin, which doesn't serve this toolchain.
      UnservedToolchain Toolchain
    | -- | The project root holds more than one such file, with their names in ascending order.
      AmbiguousPackageDescriptions [FilePath]
    | -- | Cabal-syntax can't read the package description at this path.
      UnreadablePackage FilePath PackageDescriptionFailure
    | -- | The package description at this path declares no test suite.
      PackageWithoutTestSuite FilePath
    | -- | At least one wrapper wrote a failure marker, with the markers' lines in ascending order.
      CaptureFailed [Text]
    | -- | The process of cabal didn't start.
      CabalDidNotStart
    | -- | Cabal exited with this status other than 0.
      BuildFailedWithStatus Int
    | -- | The capture file at this path doesn't decode.
      UndecodableCapture FilePath CaptureFileFailure
    | {- | The capture file at this path names this executable, which doesn't start with @/@.
      The real cabal passed an absolute path in each measurement, so the campaign stops instead of guessing which file cabal started.
      -}
      CaptureWithRelativeExecutable FilePath Text
    | -- | The capture file at this path doesn't resolve with the campaign's salt and snapshot.
      UnresolvableCapture FilePath ResolutionFailure
    | -- | The build plan gives the local test suite with this id no @bin-file@.
      SuiteWithoutExecutable Text
    | -- | No capture names the executable of the local test suite with this id.
      SuiteWithoutCapture Text
    | -- | The capture file at this path names an executable that no local test suite has.
      CaptureWithoutSuite FilePath
    | -- | More than one capture file names this executable, with their paths in ascending order.
      DuplicateCaptures FilePath [FilePath]
    | {- | Some mutable files have no current manifest.
      Each such file comes with the manifests that were stale for it, and the manifests that didn't decode come once, all in ascending order.
      -}
      MissingManifests (NonEmpty (SourcePath, [FilePath])) [FilePath]
    | -- | The plugin failed on the mutable file with this source path, with the module's detail.
      ModuleInternalError SourcePath Text
    | -- | The current manifests come from different builds of the plugin, with their paths in ascending order.
      MixedPluginBuilds [FilePath]
    | -- | The current manifests of the mutable file with this source path disagree on their outcome, with their paths in ascending order.
      DisagreeingManifests SourcePath [FilePath]
    | -- | Two different mutant records have this id.
      ConflictingMutantId MutantId
    | -- | The baseline of the suite with this id ended this way, which isn't the status 0, with the files of its standard output and its standard error.
      BaselineFailedIn Text ProcessEnding FilePath FilePath
    | -- | The baseline of the suite with this id traced this name, which isn't the id of a mutant of the campaign.
      UnknownTracedMutant Text FilePath
    | {- | The run of this mutant in the suite with this id left this name in its trace directory, which isn't the mutant's id.
      Only the active mutant's guard writes during a mutant's run, so any other name means that the run didn't run the campaign's build.
      -}
      ForeignTracedName MutantId Text FilePath
    | -- | The capture directory holds this name, which is neither a capture file nor a failure marker.
      UnexpectedCaptureEntry FilePath
    | -- | The mutant phase gave this mutant of the campaign no status.
      MutantWithoutStatus MutantId
    | -- | A report needs source text that the snapshot or the mutant's span fails to identify.
      InvalidReportSource SourcePath
    | MissingRequestedMutant MutantId
    | RejectedRequestedMutant MutantId Text Text
    | UnknownLocalPackage Text
    | -- | No local test suite has this id, with the ids of the local test suites in ascending order.
      UnknownTestSuite Text [Text]
    | InvalidGitReference String
    | {- | More than one local test suite has this @bin-file@, with the suites' ids in ascending order.
      One capture names one executable, so it can't tell which of those suites it came from.
      -}
      SharedSuiteExecutable FilePath [Text]
    | -- | The build plan holds no local test suite, so the campaign has no suite to run.
      PlanWithoutLocalTestSuite
    | -- | The build plan at this path doesn't decode.
      UndecodablePlan FilePath BuildPlanDecodeFailure
    | -- | The protocol refuses the session of the project root and the mutable files.
      RefusedSession SessionRejection
    | -- | The environment holds no variable apart from those of infector, so the capture has nothing to compare a suite's environment with.
      EnvironmentWithoutVariables
    | -- | The interpreter can't read the bytes of the file at this path.
      UnreadableFile FilePath
    | -- | The interpreter can't write the file at this path.
      UnwritableFile FilePath
    | -- | The run of the suite with this id didn't start from this executable.
      SuiteDidNotStart Text FilePath
    | -- | The run's directory at this path already exists, so the run's files wouldn't all be new.
      RunDirectoryExists FilePath
    | -- | The signal with this number ended cabal before cabal reported a result of the build.
      CabalKilledBy Int
    | -- | This path from an answer holds a character that's no Unicode scalar value, a lone surrogate for a byte that isn't UTF-8.
      PathNotUnicode FilePath
    | -- | This path from an answer doesn't start with @/@.
      PathNotAbsolute FilePath
    | -- | The system gave this many random bytes, where the campaign needs 16 for its salt.
      UnusableRandomBytes Int
    deriving stock (Eq, Show)

{- | The exit status of a failed campaign.
A failed build gives @BuildFailed@, a failed baseline gives @BaselineFailed@, and every other failure gives @InfrastructureError@.
-}
campaignExitStatus :: CampaignFailure -> ExitStatus
campaignExitStatus failure = case failure of
    BuildFailedWithStatus _ -> BuildFailed
    BaselineFailedIn{} -> BaselineFailed
    MissingPackageDescription -> InfrastructureError
    AmbiguousPackageDescriptions _ -> InfrastructureError
    UnreadablePackage _ _ -> InfrastructureError
    PluginProvisionFailed _ -> BuildFailed
    UnservedToolchain _ -> BuildFailed
    PackageWithoutTestSuite _ -> InfrastructureError
    CaptureFailed _ -> InfrastructureError
    CabalDidNotStart -> InfrastructureError
    UndecodableCapture _ _ -> InfrastructureError
    CaptureWithRelativeExecutable _ _ -> InfrastructureError
    UnresolvableCapture _ _ -> InfrastructureError
    SuiteWithoutExecutable _ -> InfrastructureError
    SuiteWithoutCapture _ -> InfrastructureError
    CaptureWithoutSuite _ -> InfrastructureError
    DuplicateCaptures _ _ -> InfrastructureError
    MissingManifests _ _ -> InfrastructureError
    ModuleInternalError _ _ -> InfrastructureError
    MixedPluginBuilds _ -> InfrastructureError
    DisagreeingManifests _ _ -> InfrastructureError
    ConflictingMutantId _ -> InfrastructureError
    UnknownTracedMutant _ _ -> InfrastructureError
    ForeignTracedName{} -> InfrastructureError
    UnexpectedCaptureEntry _ -> InfrastructureError
    InvalidGitReference _ -> UsageError
    MissingRequestedMutant _ -> UsageError
    RejectedRequestedMutant{} -> UsageError
    UnknownLocalPackage _ -> UsageError
    UnknownTestSuite _ _ -> UsageError
    InvalidReportSource _ -> InfrastructureError
    MutantWithoutStatus _ -> InfrastructureError
    SharedSuiteExecutable _ _ -> InfrastructureError
    PlanWithoutLocalTestSuite -> InfrastructureError
    UndecodablePlan _ _ -> InfrastructureError
    RefusedSession _ -> InfrastructureError
    EnvironmentWithoutVariables -> InfrastructureError
    UnreadableFile _ -> InfrastructureError
    UnwritableFile _ -> InfrastructureError
    SuiteDidNotStart _ _ -> InfrastructureError
    RunDirectoryExists _ -> InfrastructureError
    CabalKilledBy _ -> InfrastructureError
    PathNotUnicode _ -> InfrastructureError
    PathNotAbsolute _ -> InfrastructureError
    UnusableRandomBytes _ -> InfrastructureError

{- | The failure as text that starts with @infector: @ and names what failed and which file, suite, or mutant it concerns.
Missing manifests give one line for the files and then one line for each stale or undecodable manifest, and every other failure gives one line.
Every embedded path, source path, suite id, name, marker's line, compiler id, version, and detail goes through @inertText@, so none of its characters can steer a terminal.
A field that holds one line by nature escapes its line feeds like the other characters, so no embedded text can forge a line.
Only multi-line detail, the plugin's detail and the message of Cabal-syntax, keeps its line feeds.
The rendering drops the detail's trailing line feeds, each non-empty continuation line starts with two spaces, and an empty one stays empty.
The rendering itself adds no line of spaces, and a detail line that holds only spaces keeps them behind the indentation.
The failure of an unreadable package description names the first error's line, its column, and its message.
-}
renderCampaignFailure :: CampaignFailure -> Text
renderCampaignFailure failure = case failure of
    MissingPackageDescription -> line "the project root holds no .cabal file"
    AmbiguousPackageDescriptions names -> line ("the project root holds more than one .cabal file: " <> paths names)
    UnreadablePackage path IncompletePackageConfiguration -> line ("the build plan cannot resolve the configuration of " <> inert path)
    UnreadablePackage path (UnreadablePackageDescription (DescriptionError row column message :| _)) ->
        line ("Cabal-syntax can't read " <> inert path <> " at line " <> number row <> ", column " <> number column <> ": " <> detail message)
    PluginProvisionFailed reason -> line ("can't load the compiler plugin: " <> inert (Text.unpack reason))
    UnservedToolchain found ->
        line ("can't load the compiler plugin: the bundled plugin requires " <> served servedToolchains <> ", but the campaign found " <> toolchain found)
    PackageWithoutTestSuite path -> line (inert path <> " declares no test suite")
    CaptureFailed markerLines -> line ("a capture failed: " <> Text.intercalate ", " (map inertOf markerLines))
    CabalDidNotStart -> line "cabal didn't start"
    BuildFailedWithStatus status -> line ("the build failed with status " <> number status)
    UndecodableCapture path _ -> line ("the capture file " <> inert path <> " doesn't decode")
    CaptureWithRelativeExecutable path executable -> line ("the capture file " <> inert path <> " names the executable " <> inertOf executable <> ", which isn't an absolute path")
    UnresolvableCapture path _ -> line ("the capture file " <> inert path <> " doesn't fit the campaign's snapshot")
    SuiteWithoutExecutable suite -> line ("the build plan gives the suite " <> inertOf suite <> " no executable")
    SuiteWithoutCapture suite -> line ("no capture names the executable of the suite " <> inertOf suite)
    CaptureWithoutSuite path -> line ("the capture file " <> inert path <> " names no local test suite")
    DuplicateCaptures executable captures -> line ("more than one capture names the executable " <> inert executable <> ": " <> paths captures)
    MissingManifests files undecodable ->
        Text.intercalate "\n" $
            line ("no current manifest exists for " <> Text.intercalate ", " [source file | (file, _) <- toList files])
                : [line ("the manifest " <> inert manifest <> " is stale for " <> source file) | (file, stale) <- toList files, manifest <- stale]
                    <> [line ("the manifest " <> inert manifest <> " doesn't decode") | manifest <- undecodable]
    ModuleInternalError file pluginDetail -> line ("the plugin failed on " <> source file <> ": " <> detail pluginDetail)
    MixedPluginBuilds manifests -> line ("the current manifests come from different builds of the plugin: " <> paths manifests)
    DisagreeingManifests file manifests -> line ("the current manifests of " <> source file <> " disagree: " <> paths manifests)
    ConflictingMutantId mutant -> line ("two different mutants have the id " <> renderMutantId mutant)
    BaselineFailedIn suite ending standardOutput standardError ->
        line ("the baseline of the suite " <> inertOf suite <> " " <> endingText ending <> ", and its output is in " <> inert standardOutput <> " and " <> inert standardError)
    UnknownTracedMutant suite name -> line ("the baseline of the suite " <> inertOf suite <> " traced " <> inert name <> ", which is no mutant of the campaign")
    ForeignTracedName mutant suite name ->
        line ("the run of the mutant " <> renderMutantId mutant <> " in the suite " <> inertOf suite <> " left " <> inert name <> " in its trace directory, where only the active mutant writes")
    UnexpectedCaptureEntry name -> line ("the capture directory holds " <> inert name <> ", which is neither a capture nor a failure marker")
    InvalidGitReference reference -> line ("can't resolve the Git commit " <> inert reference)
    UnknownLocalPackage name -> line ("unknown local package: " <> inert (Text.unpack name))
    UnknownTestSuite name suites -> line ("unknown test suite: " <> inertOf name <> " (the project has " <> Text.intercalate ", " (map inertOf suites) <> ")")
    RejectedRequestedMutant mutant reason explanation -> line ("mutant " <> renderMutantId mutant <> " was rejected: " <> inertOf reason <> if Text.null explanation then "" else " (" <> inertOf explanation <> ")")
    MissingRequestedMutant mutant -> line ("mutant " <> renderMutantId mutant <> " is absent from the current sources")
    InvalidReportSource path -> line ("can't locate the source text for the report in " <> source path)
    MutantWithoutStatus mutant -> line ("the mutant phase gave the mutant " <> renderMutantId mutant <> " no status")
    SharedSuiteExecutable executable suites -> line ("more than one suite has the executable " <> inert executable <> ": " <> Text.intercalate ", " (map inertOf suites))
    PlanWithoutLocalTestSuite -> line "the build plan holds no local test suite"
    UndecodablePlan path _ -> line ("the build plan " <> inert path <> " doesn't decode")
    RefusedSession (UnrepresentablePath path) -> line ("the session file can't hold " <> absolute path <> ", since none of its lines can hold a line break")
    RefusedSession (FileWithoutSourcePath path) -> line ("no source path leads from the project root to " <> absolute path)
    EnvironmentWithoutVariables -> line "the environment holds no variable apart from those of infector, so a capture has nothing to compare with"
    UnreadableFile path -> line ("can't read " <> inert path)
    UnwritableFile path -> line ("can't write " <> inert path)
    SuiteDidNotStart suite executable -> line ("the suite " <> inertOf suite <> " didn't start from " <> inert executable)
    RunDirectoryExists path -> line ("the run's directory " <> inert path <> " already exists")
    CabalKilledBy signal -> line ("cabal died of signal " <> number signal)
    PathNotUnicode path -> line ("the path " <> inert path <> " isn't valid Unicode")
    PathNotAbsolute path -> line ("the path " <> inert path <> " isn't absolute")
    UnusableRandomBytes count -> line ("the system gave " <> number count <> " random bytes where the campaign needs " <> number saltLength)
  where
    line :: Text -> Text
    line = ("infector: " <>)

    {- Detail that may span lines, such as the plugin's detail or a message of Cabal-syntax, which keeps its line feeds.
    Its trailing line feeds go, and each non-empty continuation line starts with two spaces, so no line of the detail starts like a line of a rendering.
    -}
    detail :: Text -> Text
    detail text = Text.intercalate "\n" (zipWith ($) (id : repeat indented) (Text.lines (Text.dropWhileEnd (== '\n') (inertText KeepLineFeeds (Text.unpack text)))))

    indented :: Text -> Text
    indented continuation
        | Text.null continuation = continuation
        | otherwise = "  " <> continuation

    absolute :: AbsolutePath -> Text
    absolute = inertOf . renderAbsolutePath

    -- Embedded text from outside infector in a field of one line, which escapes its line feeds like everything else that could steer a terminal.
    inert :: String -> Text
    inert = inertText EscapeLineFeeds

    inertOf :: Text -> Text
    inertOf = inert . Text.unpack

    source :: SourcePath -> Text
    source = inertOf . renderSourcePath

    toolchain :: Toolchain -> Text
    toolchain (Toolchain compiler cabal) = inertOf compiler <> " with cabal-install " <> inertOf cabal

    served :: ServedToolchains -> Text
    served (ServedToolchains ghc cabal) = "GHC " <> alternatives ghc <> " with cabal-install " <> alternatives cabal
      where
        alternatives :: NonEmpty Release -> Text
        alternatives releases = case (NonEmpty.init names, NonEmpty.last names) of
            (leading@(_ : _ : _), final) -> Text.intercalate ", " leading <> ", or " <> final
            (leading, final) -> Text.intercalate " or " (leading <> [final])
          where
            names :: NonEmpty Text
            names = fmap earliest releases

        earliest :: Release -> Text
        earliest (Release series []) = renderRelease (Release series [])
        earliest release@(Release series _) = renderRelease (Release series []) <> " (" <> renderRelease release <> " or later)"

    paths :: [FilePath] -> Text
    paths = Text.intercalate ", " . map inert

    number :: Int -> Text
    number = Text.pack . show

    endingText :: ProcessEnding -> Text
    endingText ending = case ending of
        ExitedWith status -> "exited with status " <> number status
        KilledBy signal -> "died of signal " <> number signal
