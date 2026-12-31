{-# LANGUAGE OverloadedStrings #-}

-- | Each campaign failure's exit status and its rendering.
module CampaignFailureTests (campaignFailureTests) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (PropertyT, annotateShow, assert, cover, evalEither, evalMaybe, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import InertTextTests (steeringText, steers)
import Infector.Core.BuildPlan (BuildPlanDecodeFailure (MalformedPlanJson))
import Infector.Core.CampaignFailure (
    CampaignFailure (
        AmbiguousPackageDescriptions,
        BaselineFailedIn,
        BuildFailedWithStatus,
        CabalDidNotStart,
        CabalKilledBy,
        CaptureFailed,
        CaptureWithRelativeExecutable,
        CaptureWithoutSuite,
        ConflictingMutantId,
        DisagreeingManifests,
        DuplicateCaptures,
        EnvironmentWithoutVariables,
        ForeignTracedName,
        InvalidGitReference,
        InvalidReportSource,
        MissingManifests,
        MissingPackageDescription,
        MissingRequestedMutant,
        MixedPluginBuilds,
        ModuleInternalError,
        MutantWithoutStatus,
        PackageWithoutTestSuite,
        PathNotAbsolute,
        PathNotUnicode,
        PlanWithoutLocalTestSuite,
        PluginProvisionFailed,
        RefusedSession,
        RejectedRequestedMutant,
        RunDirectoryExists,
        SharedSuiteExecutable,
        SuiteDidNotStart,
        SuiteWithoutCapture,
        SuiteWithoutExecutable,
        UndecodableCapture,
        UndecodablePlan,
        UnexpectedCaptureEntry,
        UnknownLocalPackage,
        UnknownTestSuite,
        UnknownTracedMutant,
        UnreadableFile,
        UnreadablePackage,
        UnresolvableCapture,
        UnservedToolchain,
        UnusableRandomBytes,
        UnwritableFile
    ),
    campaignExitStatus,
    renderCampaignFailure,
 )
import Infector.Core.CaptureFile (CaptureFileFailure (MalformedCaptureJson))
import Infector.Core.EnvironmentChange (ResolutionFailure (StaleCapture))
import Infector.Core.ExitStatus (ExitStatus (BaselineFailed, BuildFailed, InfrastructureError, UsageError))
import Infector.Core.InertText (LineFeeds (EscapeLineFeeds, KeepLineFeeds), inertText)
import Infector.Core.MutableSources (DescriptionError (DescriptionError), PackageDescriptionFailure (UnreadablePackageDescription))
import Infector.Core.SuiteRun (ProcessEnding (ExitedWith, KilledBy))
import Infector.Core.Toolchain (Toolchain (Toolchain))
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, parseMutantId, parseSourcePath)
import Infector.Protocol.Path (AbsolutePath, parseAbsolutePath)
import Infector.Protocol.Session (SessionRejection (FileWithoutSourcePath, UnrepresentablePath))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

campaignFailureTests :: TestTree
campaignFailureTests =
    testGroup
        "campaign failures"
        [ testCase "gives a failed build BuildFailed, a failed baseline BaselineFailed, and every other failure InfrastructureError" $ do
            failures <- examples
            [(failure, campaignExitStatus failure) | (failure, _) <- failures] @?= [(failure, expectedStatus failure) | (failure, _) <- failures]
        , testCase "renders each failure from infector: on, naming what failed and which file, suite, or mutant it concerns" $ do
            failures <- examples
            [(failure, renderCampaignFailure failure) | (failure, _) <- failures] @?= failures
        , testProperty
            "renders every embedded text inert, as the inert text function does, with line feeds kept only in multi-line detail"
            (withTests 200 (property inertRenderings))
        , testProperty "lets no embedded text forge a line, so every line beyond the rendering's own starts with two spaces" (withTests 200 (property unforgedLines))
        , testCase "indents each non-empty continuation line of multi-line detail by two spaces and drops its trailing line feeds" $ do
            layout <- sourcePath "src/Layout.hs"
            map
                renderCampaignFailure
                [ ModuleInternalError layout "first\nsecond\n"
                , ModuleInternalError layout "first\n\nthird\n\n"
                , ModuleInternalError layout "first\n  \nthird"
                , ModuleInternalError layout "first\n  second"
                , UnreadablePackage "/work/layout/layout.cabal" (UnreadablePackageDescription (DescriptionError 3 5 "unexpected\nfield" :| []))
                , PackageWithoutTestSuite "/work/layout/a\nb.cabal"
                ]
                @?= [ "infector: the plugin failed on src/Layout.hs: first\n  second"
                    , "infector: the plugin failed on src/Layout.hs: first\n\n  third"
                    , "infector: the plugin failed on src/Layout.hs: first\n    \n  third"
                    , "infector: the plugin failed on src/Layout.hs: first\n    second"
                    , "infector: Cabal-syntax can't read /work/layout/layout.cabal at line 3, column 5: unexpected\n  field"
                    , "infector: /work/layout/a<U+000A>b.cabal declares no test suite"
                    ]
        ]

{- | Every failure that embeds a path, a source path, a suite id, a name, or a detail, rendered with generated text in that place.
The rendering holds no character that can steer a terminal but a line feed of multi-line detail.
It also equals the rendering of the text that the inert text function already escaped, so the escape is the function's own.
A place that holds one line by nature escapes its line feeds, and multi-line detail keeps them.
-}
inertRenderings :: PropertyT IO ()
inertRenderings = do
    text <- forAll steeringText
    layout <- evalEither (parseSourcePath "src/Layout.hs")
    mutant <- evalEither (parseMutantId "0123456789abcdef")
    -- A Text replaces a lone surrogate, so a failure that holds a Text gets the text that the Text holds.
    let held :: Text
        held = Text.pack text
        oneLine :: String -> Text
        oneLine = inertText EscapeLineFeeds
        -- A source path refuses a backslash, so its generated part has none.
        sourceText :: Text
        sourceText = Text.filter (/= '\\') held
    source <- evalEither (parseSourcePath ("src/" <> sourceText))
    escapedSource <- evalEither (parseSourcePath ("src/" <> oneLine (Text.unpack sourceText)))
    absolute <- evalMaybe (parseAbsolutePath ("/work/" <> held))
    escapedAbsolute <- evalMaybe (parseAbsolutePath ("/work/" <> oneLine (Text.unpack held)))
    let pairs :: [(CampaignFailure, CampaignFailure)]
        pairs =
            [(failure text, failure (Text.unpack (oneLine text))) | failure <- pathFailures layout mutant]
                <> [(failure held, failure (oneLine (Text.unpack held))) | failure <- textFailures mutant]
                <> [(failure source, failure escapedSource) | failure <- sourceFailures]
                <> [(failure absolute, failure escapedAbsolute) | failure <- absoluteFailures]
                <> [(failure held, failure (inertText KeepLineFeeds (Text.unpack held))) | failure <- detailFailures layout]
    for_ pairs $ \(raw, escaped) -> do
        annotateShow raw
        assert (Text.all (\character -> character == '\n' || not (steers character)) (renderCampaignFailure raw))
        renderCampaignFailure raw === renderCampaignFailure escaped

{- | Every failure with generated text in each place, beside the same failure with plain text there.
The non-empty lines that don't start with two spaces are exactly as many as in the plain rendering, and each of them starts with @infector: @.
A place that holds one line by nature adds no line at all.
-}
unforgedLines :: PropertyT IO ()
unforgedLines = do
    text <- forAll (Gen.frequency [(1, steeringText), (1, (\before after -> before <> "\ninfector: forged" <> after) <$> steeringText <*> steeringText)])
    cover 40 "the text holds a line feed" ('\n' `elem` text)
    layout <- evalEither (parseSourcePath "src/Layout.hs")
    mutant <- evalEither (parseMutantId "0123456789abcdef")
    for_ (zip (generatedFailures layout mutant text) (generatedFailures layout mutant "plain")) $ \((detail, failure), (_, plain)) -> do
        annotateShow failure
        let rendered :: [Text]
            rendered = Text.splitOn "\n" (renderCampaignFailure failure)
            own :: [Text]
            own = filter (\line -> not (Text.null line || Text.isPrefixOf "  " line)) rendered
            built :: [Text]
            built = Text.splitOn "\n" (renderCampaignFailure plain)
        length own === length built
        assert (all (Text.isPrefixOf "infector: ") own)
        if detail then pure () else length rendered === length built

-- | Every failure with this text in one place, and whether that place holds multi-line detail.
generatedFailures :: SourcePath -> MutantId -> String -> [(Bool, CampaignFailure)]
generatedFailures layout mutant text =
    [(False, failure text) | failure <- pathFailures layout mutant]
        <> [(False, failure held) | failure <- textFailures mutant]
        <> [(False, failure source) | Right source <- [parseSourcePath ("src/" <> Text.filter (/= '\\') held)], failure <- sourceFailures]
        <> [(False, failure absolute) | Just absolute <- [parseAbsolutePath ("/work/" <> held)], failure <- absoluteFailures]
        <> [(True, failure held) | failure <- detailFailures layout]
  where
    held :: Text
    held = Text.pack text

-- | Each failure with multi-line detail in one place: the plugin's detail or Cabal-syntax's message.
detailFailures :: SourcePath -> [Text -> CampaignFailure]
detailFailures layout =
    [ ModuleInternalError layout
    , \message -> UnreadablePackage "/work/layout/layout.cabal" (UnreadablePackageDescription (DescriptionError 3 5 message :| []))
    ]

-- | Each failure with a path or a file's name in one place.
pathFailures :: SourcePath -> MutantId -> [FilePath -> CampaignFailure]
pathFailures layout mutant =
    [ \path -> AmbiguousPackageDescriptions [path, "/work/layout/b.cabal"]
    , \path -> UnreadablePackage path (UnreadablePackageDescription (DescriptionError 3 5 "unexpected" :| []))
    , PackageWithoutTestSuite
    , (`UndecodableCapture` MalformedCaptureJson)
    , (`CaptureWithRelativeExecutable` "dist/layout-test")
    , (`UnresolvableCapture` StaleCapture)
    , CaptureWithoutSuite
    , \path -> DuplicateCaptures path ["/work/run/captures/a.json"]
    , DuplicateCaptures "/work/layout/layout-test" . pure
    , \path -> MissingManifests ((layout, [path]) :| []) [path]
    , MixedPluginBuilds . pure
    , DisagreeingManifests layout . pure
    , \path -> BaselineFailedIn "layout:test:layout-test" (ExitedWith 1) path path
    , UnknownTracedMutant "layout:test:layout-test"
    , ForeignTracedName mutant "layout:test:layout-test"
    , UnexpectedCaptureEntry
    , (`SharedSuiteExecutable` ["layout:test:a"])
    , (`UndecodablePlan` MalformedPlanJson "cut")
    , UnreadableFile
    , UnwritableFile
    , SuiteDidNotStart "layout:test:layout-test"
    , RunDirectoryExists
    , PathNotUnicode
    , PathNotAbsolute
    ]

-- | Each failure with a suite id, a marker's line, a compiler id, or a version of cabal-install in one place.
textFailures :: MutantId -> [Text -> CampaignFailure]
textFailures mutant =
    [ \markerLine -> CaptureFailed [markerLine, "missing-salt"]
    , \compiler -> UnservedToolchain (Toolchain compiler "3.18.2.0")
    , UnservedToolchain . Toolchain "ghc-9.12.4"
    , CaptureWithRelativeExecutable "/work/run/captures/a.json"
    , SuiteWithoutExecutable
    , SuiteWithoutCapture
    , \suite -> BaselineFailedIn suite (ExitedWith 1) "/work/run/baseline/1.stdout" "/work/run/baseline/1.stderr"
    , (`UnknownTracedMutant` "fedcba9876543210")
    , \suite -> ForeignTracedName mutant suite "fedcba9876543210"
    , \suite -> SharedSuiteExecutable "/work/layout/layout-test" [suite, "layout:test:b"]
    , (`SuiteDidNotStart` "/work/layout/layout-test")
    , (`UnknownTestSuite` ["layout:test:a"])
    , \suite -> UnknownTestSuite "absent" [suite, "layout:test:b"]
    ]

-- | Each failure with an absolute path in one place, which an absolute path's parser accepts with any character after its first slash.
absoluteFailures :: [AbsolutePath -> CampaignFailure]
absoluteFailures = [RefusedSession . UnrepresentablePath, RefusedSession . FileWithoutSourcePath]

-- | Each failure with a source path in one place, which a source path's parser accepts with any character but a backslash.
sourceFailures :: [SourcePath -> CampaignFailure]
sourceFailures =
    [ \file -> MissingManifests ((file, ["/work/build/a.infector.json"]) :| []) []
    , (`ModuleInternalError` "panic")
    , (`DisagreeingManifests` ["/work/build/a.infector.json"])
    ]

{- | The exit status that each failure must have.
The match names every constructor, so a new failure without a row here stops the build.
-}
expectedStatus :: CampaignFailure -> ExitStatus
expectedStatus failure = case failure of
    MissingPackageDescription -> InfrastructureError
    AmbiguousPackageDescriptions _ -> InfrastructureError
    UnreadablePackage _ _ -> InfrastructureError
    PluginProvisionFailed _ -> BuildFailed
    UnservedToolchain _ -> BuildFailed
    PackageWithoutTestSuite _ -> InfrastructureError
    CaptureFailed _ -> InfrastructureError
    CabalDidNotStart -> InfrastructureError
    BuildFailedWithStatus _ -> BuildFailed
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
    BaselineFailedIn{} -> BaselineFailed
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

-- | One example of each failure, two of a failed baseline, with its rendering.
examples :: IO [(CampaignFailure, Text)]
examples = do
    layout <- sourcePath "src/Layout.hs"
    other <- sourcePath "src/Other.hs"
    mutant <- mutantId "0123456789abcdef"
    unrepresentable <- maybe (assertFailure "expected an absolute path") pure (parseAbsolutePath "/work/layout/src/A\rB.hs")
    foreignFile <- maybe (assertFailure "expected an absolute path") pure (parseAbsolutePath "/work/other/src/Other.hs")
    pure
        [ (MissingPackageDescription, "infector: the project root holds no .cabal file")
        , (AmbiguousPackageDescriptions ["a.cabal", "b.cabal"], "infector: the project root holds more than one .cabal file: a.cabal, b.cabal")
        , (UnreadablePackage "/work/layout/layout.cabal" (UnreadablePackageDescription (DescriptionError 3 5 "unexpected" :| [])), "infector: Cabal-syntax can't read /work/layout/layout.cabal at line 3, column 5: unexpected")
        , (PackageWithoutTestSuite "/work/layout/layout.cabal", "infector: /work/layout/layout.cabal declares no test suite")
        , (CaptureFailed ["missing-salt", "value-not-unicode PATH"], "infector: a capture failed: missing-salt, value-not-unicode PATH")
        , (PluginProvisionFailed "offline build failed", "infector: can't load the compiler plugin: offline build failed")
        ,
            ( UnservedToolchain (Toolchain "ghc-9.8.4" "3.18.2.0")
            , "infector: can't load the compiler plugin: the bundled plugin requires GHC 9.10, 9.12, or 9.14 with cabal-install 3.16 (3.16.1.0 or later) or 3.18, but the campaign found ghc-9.8.4 with cabal-install 3.18.2.0"
            )
        , (CabalDidNotStart, "infector: cabal didn't start")
        , (BuildFailedWithStatus 1, "infector: the build failed with status 1")
        , (CabalKilledBy 9, "infector: cabal died of signal 9")
        , (PathNotUnicode "/work/a\xDCFF\&b", "infector: the path /work/a<U+DCFF>b isn't valid Unicode")
        , (PathNotAbsolute "work/a\nb", "infector: the path work/a<U+000A>b isn't absolute")
        , (UnusableRandomBytes 8, "infector: the system gave 8 random bytes where the campaign needs 16")
        , (UndecodableCapture "/work/run/captures/a.json" MalformedCaptureJson, "infector: the capture file /work/run/captures/a.json doesn't decode")
        , (CaptureWithRelativeExecutable "/work/run/captures/a.json" "dist\nlayout-test", "infector: the capture file /work/run/captures/a.json names the executable dist<U+000A>layout-test, which isn't an absolute path")
        , (UnresolvableCapture "/work/run/captures/a.json" StaleCapture, "infector: the capture file /work/run/captures/a.json doesn't fit the campaign's snapshot")
        , (SuiteWithoutExecutable "layout:test:layout-test", "infector: the build plan gives the suite layout:test:layout-test no executable")
        , (SuiteWithoutCapture "layout:test:layout-test", "infector: no capture names the executable of the suite layout:test:layout-test")
        , (CaptureWithoutSuite "/work/run/captures/a.json", "infector: the capture file /work/run/captures/a.json names no local test suite")
        , (DuplicateCaptures "/work/layout/layout-test" ["/work/run/captures/a.json", "/work/run/captures/b.json"], "infector: more than one capture names the executable /work/layout/layout-test: /work/run/captures/a.json, /work/run/captures/b.json")
        ,
            ( MissingManifests ((layout, ["/work/build/a.infector.json"]) :| [(other, [])]) ["/work/build/b.infector.json"]
            , Text.intercalate
                "\n"
                [ "infector: no current manifest exists for src/Layout.hs, src/Other.hs"
                , "infector: the manifest /work/build/a.infector.json is stale for src/Layout.hs"
                , "infector: the manifest /work/build/b.infector.json doesn't decode"
                ]
            )
        , (ModuleInternalError layout "panic", "infector: the plugin failed on src/Layout.hs: panic")
        , (MixedPluginBuilds ["/work/build/a.infector.json", "/work/build/b.infector.json"], "infector: the current manifests come from different builds of the plugin: /work/build/a.infector.json, /work/build/b.infector.json")
        , (DisagreeingManifests layout ["/work/build/a.infector.json", "/work/build/b.infector.json"], "infector: the current manifests of src/Layout.hs disagree: /work/build/a.infector.json, /work/build/b.infector.json")
        , (ConflictingMutantId mutant, "infector: two different mutants have the id 0123456789abcdef")
        , (BaselineFailedIn "layout:test:layout-test" (ExitedWith 1) "/work/run/baseline/1.stdout" "/work/run/baseline/1.stderr", "infector: the baseline of the suite layout:test:layout-test exited with status 1, and its output is in /work/run/baseline/1.stdout and /work/run/baseline/1.stderr")
        , (BaselineFailedIn "layout:test:layout-test" (KilledBy 9) "/work/run/baseline/1.stdout" "/work/run/baseline/1.stderr", "infector: the baseline of the suite layout:test:layout-test died of signal 9, and its output is in /work/run/baseline/1.stdout and /work/run/baseline/1.stderr")
        , (UnknownTracedMutant "layout:test:layout-test" "fedcba9876543210", "infector: the baseline of the suite layout:test:layout-test traced fedcba9876543210, which is no mutant of the campaign")
        , (ForeignTracedName mutant "layout:test:layout-test" "fedcba9876543210", "infector: the run of the mutant 0123456789abcdef in the suite layout:test:layout-test left fedcba9876543210 in its trace directory, where only the active mutant writes")
        , (UnexpectedCaptureEntry ".0123456789abcdef.json4242.tmp", "infector: the capture directory holds .0123456789abcdef.json4242.tmp, which is neither a capture nor a failure marker")
        , (InvalidGitReference "missing", "infector: can't resolve the Git commit missing")
        , (UnknownLocalPackage "absent", "infector: unknown local package: absent")
        , (UnknownTestSuite "absent" ["layout:test:a", "layout:test:b"], "infector: unknown test suite: absent (the project has layout:test:a, layout:test:b)")
        , (RejectedRequestedMutant mutant "span-text-mismatch" "preprocessed", "infector: mutant 0123456789abcdef was rejected: span-text-mismatch (preprocessed)")
        , (MissingRequestedMutant mutant, "infector: mutant 0123456789abcdef is absent from the current sources")
        , (InvalidReportSource other, "infector: can't locate the source text for the report in src/Other.hs")
        , (MutantWithoutStatus mutant, "infector: the mutant phase gave the mutant 0123456789abcdef no status")
        , (SharedSuiteExecutable "/work/layout/layout-test" ["layout:test:a", "layout:test:b"], "infector: more than one suite has the executable /work/layout/layout-test: layout:test:a, layout:test:b")
        , (PlanWithoutLocalTestSuite, "infector: the build plan holds no local test suite")
        , (UndecodablePlan "/work/layout/dist-infector/cache/plan.json" (MalformedPlanJson "cut"), "infector: the build plan /work/layout/dist-infector/cache/plan.json doesn't decode")
        , (RefusedSession (UnrepresentablePath unrepresentable), "infector: the session file can't hold /work/layout/src/A<U+000D>B.hs, since none of its lines can hold a line break")
        , (RefusedSession (FileWithoutSourcePath foreignFile), "infector: no source path leads from the project root to /work/other/src/Other.hs")
        , (EnvironmentWithoutVariables, "infector: the environment holds no variable apart from those of infector, so a capture has nothing to compare with")
        , (UnreadableFile "/work/layout/src/Layout.hs", "infector: can't read /work/layout/src/Layout.hs")
        , (UnwritableFile "/work/layout/dist-infector/.gitignore", "infector: can't write /work/layout/dist-infector/.gitignore")
        , (SuiteDidNotStart "layout:test:layout-test" "/work/layout/layout-test", "infector: the suite layout:test:layout-test didn't start from /work/layout/layout-test")
        , (RunDirectoryExists "/work/layout/dist-infector/infector/runs/0123456789abcdef", "infector: the run's directory /work/layout/dist-infector/infector/runs/0123456789abcdef already exists")
        ]

sourcePath :: Text -> IO SourcePath
sourcePath path = either (\rejection -> assertFailure ("expected a source path, but got " <> show rejection)) pure (parseSourcePath path)

mutantId :: Text -> IO MutantId
mutantId digits = either (\rejection -> assertFailure ("expected a mutant id, but got " <> show rejection)) pure (parseMutantId digits)
