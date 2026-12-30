{-# LANGUAGE OverloadedStrings #-}

{- | A small project in the model world: one package with two library modules, one test suite, and four mutants of @src/Layout.hs@.
The plan and the manifests come from the library's own types and encoders, so a scenario can't spell a format by hand.
Every environment here is synthetic.
-}
module LayoutProject (
    Fixture (..),
    fixture,
    layoutWorld,
    arguments,
    root,
    suiteId,
    suiteArguments,
    suiteExecutable,
    sessionFile,
    runDirectoryOf,
    expectedReport,
    expectedReportWithRuns,
    completedReport,
    interruptedReport,
    interruptedGroupedReport,
    reportWithAnnotations,
    groupedWorld,
    internalLibraryPlan,
    mixedLibraryPlan,
    planWith,
    actsOf,
    twoSuiteWorld,
    projectWorld,
    doctestsExecutable,
    doctestsId,
    manifestOf,
    descriptionWith,
    layoutSource,
    otherSource,
) where

import CampaignWorld (Entry (Directory, RegularFile), SuiteAct (SuiteAct), World (World, worldCabal, worldCapacity, worldClock, worldDeadlines, worldDurations, worldElapsed, worldEntries, worldEnvironment, worldExecutable, worldInterruption, worldLog, worldOutputBytes, worldRandom, worldRoot, worldSeparator, worldSuites, worldUnwritable, worldWaits), WorldCabal (WorldCabal, cabalAbiTag, cabalAdded, cabalCaptureExtras, cabalEnding, cabalOutputs, cabalPrepended, cabalRemoved, cabalSession, cabalSuites), cabalSpelling, interfaceResponse, (</>))
import CompositionExamples (composedOf)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Kind (Type)
import Data.List (sort, sortOn, stripPrefix)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Infector.BundledPlugin (bundledPluginBuild)
import Infector.Core.CaptureProtocol (RunId, runIdOf, saltFromBytes)
import Infector.Core.EnvironmentChange (SearchPathItem (AddedSegment, InheritedValue), VariableChange (Removed, SetTo))
import Infector.Core.ExitStatus (ExitStatus (Interrupted))
import Infector.Core.Interruption (InterruptingSignal)
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith))
import Infector.Core.Report (BaselineStatus (BaselinePassed), Report (Report), ReportAnnotations (ReportAnnotations), ReportedMutant (ReportedMutant), SuiteRecord (SuiteRecord), encodeReportWithAnnotations)
import Infector.Core.Result (MutantStatus (Killed, NotActivated, NotReached, Survived))
import Infector.Core.Workspace (runDirectory, sessionFilePath)
import Infector.Protocol.BooleanProof (ProofInput (PeerProof), RuleScope (RuleScope), encodeRuleScope)
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation),
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (Instrumented),
    MutantRecord (MutantRecord),
    PluginIdentity (PluginIdentity),
    SourceFile (SourceFile),
    encodeManifest,
    mutantRecordId,
    withProofInputs,
 )
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, parseOperatorId, parseSourcePath, renderMutantId, sourceSpan)
import Infector.Protocol.Path (parseAbsolutePath)
import Infector.Protocol.Session (SessionDigest, encodeSession, session, sessionDigest)
import Infector.Protocol.SourceText (sourceText)

-- | The project's values that scenarios compare with.
type Fixture :: Type
data Fixture = Fixture
    { fixtureLayout :: SourcePath
    , fixtureOther :: SourcePath
    , fixtureRecords :: [(MutantRecord, MutantStatus)]
    -- ^ The four mutants of @src/Layout.hs@ with the status that the default suite gives each.
    , fixtureIds :: [MutantId]
    -- ^ The ids of those mutants in the same order: killed, survived, not reached, and not activated.
    , fixtureSession :: ByteString
    , fixtureDigest :: SessionDigest
    , fixtureRun :: RunId
    -- ^ The run id of the world's first random bytes.
    }

root :: FilePath
root = "/work/layout"

suiteId :: Text
suiteId = "layout:test:layout-test"

-- | The test options that cabal passes to every suite, which the capture records and every run repeats.
suiteArguments :: [String]
suiteArguments = ["--hide-successes"]

suiteExecutable :: FilePath
suiteExecutable = root </> "dist-infector/build/layout-test/layout-test"

-- | The command line of a campaign with a report at @/work/report.json@.
arguments :: [String]
arguments = ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "infector-plugin-0-inplace", "--report", "json=/work/report.json"]

layoutSource :: ByteString
layoutSource = "module Layout where\n\nadd :: Int -> Int\nadd x = x + 1\n"

otherSource :: ByteString
otherSource = "module Other where\n"

-- | The package description with the library and a test suite of each of these names.
descriptionWith :: [Text] -> ByteString
descriptionWith suites =
    encodeUtf8 . Text.unlines $
        [ "cabal-version: 3.0"
        , "name: layout"
        , "version: 0"
        , "library"
        , "  exposed-modules: Layout Other"
        , "  hs-source-dirs: src"
        , "  build-depends: base"
        , "  default-language: Haskell2010"
        ]
            <> concat
                [ [ "test-suite " <> name
                  , "  type: exitcode-stdio-1.0"
                  , "  main-is: Main.hs"
                  , "  hs-source-dirs: test"
                  , "  build-depends: base, layout"
                  , "  default-language: Haskell2010"
                  ]
                | name <- suites
                ]

-- | The second suite's executable in a project of two suites.
doctestsExecutable :: FilePath
doctestsExecutable = root </> "dist-infector/build/layout-doctests/layout-doctests"

-- | The id of the second suite, which comes before the first in ascending order.
doctestsId :: Text
doctestsId = "layout:test:layout-doctests"

-- | The values of the project, which fail the test when a library parser refuses one of them.
fixture :: Either String Fixture
fixture = do
    rootPath <- maybe (Left "the root isn't absolute") Right (parseAbsolutePath (Text.pack root))
    files <- maybe (Left "a mutable file isn't absolute") Right (traverse (parseAbsolutePath . Text.pack . (root </>)) ["src/Layout.hs", "src/Other.hs"])
    campaignSession <- either (Left . show) Right (session rootPath (Set.fromList files))
    layout <- either (Left . show) Right (parseSourcePath "src/Layout.hs")
    other <- either (Left . show) Right (parseSourcePath "src/Other.hs")
    operator <- either (Left . show) Right (parseOperatorId "arithmetic-operator")
    spans <- either (Left . show) Right (traverse (\line -> sourceSpan line 9 line 10) [3, 5, 7, 9])
    salt <- maybe (Left "16 bytes make no salt") Right (saltFromBytes firstRandom)
    let records = [MutantRecord operator "plus-to-minus" siteSpan "+" "-" ("add" :| []) 1 Nothing | siteSpan <- spans]
        encoded = encodeSession campaignSession
    pure
        Fixture
            { fixtureLayout = layout
            , fixtureOther = other
            , fixtureRecords = zip records [Killed, Survived, NotReached, NotActivated]
            , fixtureIds = map (mutantRecordId layout) records
            , fixtureSession = encoded
            , fixtureDigest = sessionDigest encoded
            , fixtureRun = runIdOf salt
            }

firstRandom :: ByteString
firstRandom = ByteString.pack [1 .. 16]

-- | The session file of the project's session.
sessionFile :: Fixture -> FilePath
sessionFile values = sessionFilePath root (fixtureDigest values)

-- | The run's directory of the world's first random bytes.
runDirectoryOf :: Fixture -> FilePath
runDirectoryOf values = runDirectory root (fixtureRun values)

{- | The default suite's acts: its baseline traces the killed, the survived, and the not-activated mutant.
The killed mutant fails with a witness, the survived mutant passes with one, and the not-activated mutant passes without one.
-}
actsOf :: Fixture -> [(Maybe String, SuiteAct)]
actsOf values = case map (Text.unpack . renderMutantId) (fixtureIds values) of
    [killed, survived, _, notActivated] ->
        [ (Nothing, SuiteAct [killed, survived, notActivated] (Just (ExitedWith 0)))
        , (Just killed, SuiteAct [killed] (Just (ExitedWith 1)))
        , (Just survived, SuiteAct [survived] (Just (ExitedWith 0)))
        , (Just notActivated, SuiteAct [] (Just (ExitedWith 0)))
        ]
    _ -> []

-- | The world of the project before the campaign.
layoutWorld :: Fixture -> World
layoutWorld values = projectWorld values [("layout-test", suiteExecutable, actsOf values)]

{- | The world of a project with a second suite, @layout:test:layout-doctests@, which comes first in ascending order.
The first acts are the new suite's, and the second are those of @layout:test:layout-test@.
-}
twoSuiteWorld :: Fixture -> [(Maybe String, SuiteAct)] -> [(Maybe String, SuiteAct)] -> World
twoSuiteWorld values doctestsActs layoutActs = projectWorld values [("layout-doctests", doctestsExecutable, doctestsActs), ("layout-test", suiteExecutable, layoutActs)]

-- | The world of the project with a test suite of each name, executable, and acts.
projectWorld :: Fixture -> [(Text, FilePath, [(Maybe String, SuiteAct)])] -> World
projectWorld values suites =
    World
        { worldRoot = root
        , worldEntries =
            Map.fromList
                [ ("/", Directory)
                , ("/work", Directory)
                , (root, Directory)
                , (root </> "layout.cabal", RegularFile (descriptionWith [name | (name, _, _) <- suites]))
                , (root </> "README.md", RegularFile "layout\n")
                , (root </> "src", Directory)
                , (root </> "src/Layout.hs", RegularFile layoutSource)
                , (root </> "src/Other.hs", RegularFile otherSource)
                , (root </> "test", Directory)
                , (root </> "test/Main.hs", RegularFile "main :: IO ()\nmain = pure ()\n")
                , ("/work/bin", Directory)
                , ("/work/bin/infector", RegularFile "infector executable\n")
                ]
        , worldEnvironment = [("PATH", "/usr/bin:/bin"), ("HOME", "/work/home"), ("LANG", "C"), ("INFECTOR_ACTIVE", "0000000000000000")]
        , worldRandom = [firstRandom, ByteString.pack [17 .. 32]]
        , worldClock = []
        , worldElapsed = 0
        , worldDurations = Map.empty
        , worldOutputBytes = Map.empty
        , worldDeadlines = []
        , worldExecutable = "/work/bin/infector"
        , worldSeparator = ':'
        , worldCabal =
            WorldCabal
                { cabalEnding = Just (ExitedWith 0)
                , cabalAbiTag = Just "ghc-9.8.4-6f4d"
                , cabalAdded = ("HASKELL_DIST_DIR", root </> "dist-infector/build/layout-0")
                , cabalPrepended = root </> "dist-infector/bin"
                , cabalRemoved = Just "LANG"
                , cabalSuites = [(executable, suiteArguments, root) | (_, executable, _) <- suites]
                , cabalOutputs =
                    [ ("cache/plan.json", RegularFile (planWith [(name, executable) | (name, executable, _) <- suites]))
                    , ("build/layout-0/build/Layout.infector.json", RegularFile (encodeManifest (manifestOf values (fixtureLayout values) "Layout" layoutSource (map fst (fixtureRecords values)))))
                    , ("build/layout-0/build/Other.infector.json", RegularFile (encodeManifest (manifestOf values (fixtureOther values) "Other" otherSource [])))
                    ]
                        <> [(below, RegularFile "suite executable\n") | (_, executable, _) <- suites, Just below <- [stripPrefix (root </> "dist-infector/") executable]]
                , cabalSession = fixtureSession values
                , cabalCaptureExtras = []
                }
        , worldSuites = Map.fromList [(executable, acts) | (_, executable, acts) <- suites]
        , worldUnwritable = Set.empty
        , worldCapacity = Map.empty
        , worldInterruption = Nothing
        , worldWaits = 0
        , worldLog = []
        }

{- | A world of the project as 'projectWorld' gives it, whose cabal writes manifests of the bundled plugin, with a certificate of the pair of the two smallest mutant ids.
The manifest of @src/Layout.hs@ sits beside the module's compiler interface, which names the witness of a compilation with the rewriting of rules off.
A campaign with @--group-duplicates@ thus may take the mutant of the greater id as the duplicate of the other.
-}
groupedWorld :: Fixture -> World -> World
groupedWorld values world = world{worldCabal = cabal{cabalOutputs = filter ((`notElem` replaced) . fst) (cabalOutputs cabal) <> grouped}}
  where
    cabal = worldCabal world
    directory :: FilePath
    directory = "build/layout-0/build/"
    replaced = [directory <> "Layout.infector.json", directory <> "Other.infector.json"]
    witness = root </> "dist-infector" </> directory <> "Layout.hi.infector-rules"
    scope = encodeRuleScope bundledPluginBuild (fixtureDigest values) (RuleScope True Nothing)
    bundled manifest = manifest{manifestPlugin = PluginIdentity "0" bundledPluginBuild}
    records = map fst (fixtureRecords values)
    certified = case sort (fixtureIds values) of
        left : right : _ -> withProofInputs (Instrumentation records [] []) (Map.singleton left [PeerProof right [1] [1] "%?!>0[4]uu" "%?l0[4]uu"])
        _ -> Instrumented (Instrumentation records [] [])
    grouped =
        [ (directory <> "Layout.hi", RegularFile (interfaceResponse Nothing [(witness, scope)]))
        , (directory <> "Layout.hi.infector-rules", RegularFile scope)
        , (directory <> "Layout.hi.infector.json", RegularFile (encodeManifest (bundled (manifestOf values (fixtureLayout values) "Layout" layoutSource records)){manifestOutcome = certified}))
        , (directory <> "Other.infector.json", RegularFile (encodeManifest (bundled (manifestOf values (fixtureOther values) "Other" otherSource []))))
        ]

manifestOf :: Fixture -> SourcePath -> Text -> ByteString -> [MutantRecord] -> Manifest
manifestOf values path moduleName source records =
    Manifest
        { manifestPlugin = PluginIdentity "0" (digestOf "plugin build")
        , manifestSession = fixtureDigest values
        , manifestUnit = "layout-0-inplace"
        , manifestModule = moduleName
        , manifestSource = SourceFile path (digestOf source)
        , manifestOutcome = Instrumented (Instrumentation records [] [])
        }

-- | The plan of the project: the library and the test suites of one local package, each suite with its executable.
planWith :: [(Text, FilePath)] -> ByteString
planWith = layoutPlan ["lib"] []

-- | The suite depends on an internal library and the public library of each named package.
internalLibraryPlan :: [Text] -> ByteString
internalLibraryPlan packages = layoutPlan ["lib:helper"] packages [("layout-test", suiteExecutable)]

-- | The plan lists a library and an executable in the same unit.
mixedLibraryPlan :: ByteString
mixedLibraryPlan = layoutPlan ["lib", "exe:print-layout"] [] [("layout-test", suiteExecutable)]

layoutPlan :: [Text] -> [Text] -> [(Text, FilePath)] -> ByteString
layoutPlan components dependencies suites =
    Lazy.toStrict . encode $
        object
            [ "compiler-id" .= ("ghc-9.14.1" :: Text)
            , "arch" .= ("aarch64" :: Text)
            , "os" .= ("osx" :: Text)
            , "install-plan" .= (libraries <> tests)
            ]
  where
    libraries = layout "layout-0-inplace" components Nothing : [unit name (root </> Text.unpack name) (name <> "-0-inplace") ["lib"] Nothing | name <- dependencies]
    tests = [layout ("layout-0-inplace-" <> name) ["test:" <> name] (Just executable) | (name, executable) <- suites]
    layout = unit "layout" (root <> "/.")
    unit :: Text -> FilePath -> Text -> [Text] -> Maybe FilePath -> Value
    unit package directory identifier names binFile =
        object $
            [ "id" .= identifier
            , "pkg-name" .= package
            , "type" .= ("configured" :: Text)
            , "style" .= ("local" :: Text)
            , "pkg-src" .= object ["type" .= ("local" :: Text), "path" .= directory]
            , "dist-dir" .= (root </> "dist-infector/build" </> (Text.unpack package <> "-0"))
            ]
                <> ( case names of
                        [name] -> ["component-name" .= name]
                        _ -> ["components" .= Map.fromList [(name, object []) | name <- names]]
                   )
                <> maybe [] (\path -> ["depends" .= map (<> "-0-inplace") ("layout" : dependencies), "bin-file" .= path]) binFile

{- | The report's bytes of a campaign with these suites by id and plan executable, each with cabal's three changes, and each mutant with its default status.
The report names each executable as cabal spelled it when it started the suite.
-}
expectedReport :: Fixture -> ByteString
expectedReport values =
    expectedReportWithRuns values [(suiteId, suiteExecutable)] [[(suiteId, Killed)], [(suiteId, Survived)], [], [(suiteId, NotActivated)]]

expectedReportWithRuns :: Fixture -> [(Text, FilePath)] -> [[(Text, MutantStatus)]] -> ByteString
expectedReportWithRuns values = reportOf values Nothing (map snd (fixtureRecords values))

-- | The report of a completed campaign of the default project, whose mutants have these statuses and these runs, both in the order of the fixture's ids.
completedReport :: Fixture -> [MutantStatus] -> [[(Text, MutantStatus)]] -> ByteString
completedReport values statuses = reportOf values Nothing statuses [(suiteId, suiteExecutable)]

{- | The report of a campaign of the default project that this signal interrupted among the mutant runs.
The mutants have these statuses and these runs, both in the order of the fixture's ids.
-}
interruptedReport :: Fixture -> InterruptingSignal -> [MutantStatus] -> [[(Text, MutantStatus)]] -> ByteString
interruptedReport values signal statuses = reportOf values (Just (Interrupted signal)) statuses [(suiteId, suiteExecutable)]

{- | The report of a campaign of the grouped project that this signal interrupted among the mutant runs, with these duplicates, each by its id and its representative's.
The mutants have these statuses and these runs, both in the order of the fixture's ids.
-}
interruptedGroupedReport :: Fixture -> InterruptingSignal -> Map MutantId MutantId -> [MutantStatus] -> [[(Text, MutantStatus)]] -> ByteString
interruptedGroupedReport values signal duplicates statuses = reportWithDuplicates values duplicates (Just (Interrupted signal)) statuses [(suiteId, suiteExecutable)]

{- | The report with this exit status of a failure, these statuses of the mutants, these suites, and these runs.
The statuses and the runs follow the order of the fixture's ids.
-}
reportOf :: Fixture -> Maybe ExitStatus -> [MutantStatus] -> [(Text, FilePath)] -> [[(Text, MutantStatus)]] -> ByteString
reportOf values = reportWithDuplicates values Map.empty

-- | The report as 'reportOf' gives it, with these duplicates, each by its id and its representative's.
reportWithDuplicates :: Fixture -> Map MutantId MutantId -> Maybe ExitStatus -> [MutantStatus] -> [(Text, FilePath)] -> [[(Text, MutantStatus)]] -> ByteString
reportWithDuplicates values duplicates = reportWithAnnotations values (ReportAnnotations duplicates Map.empty Map.empty) BaselinePassed

-- | Render the fixture's report with annotations and a baseline status.
reportWithAnnotations :: Fixture -> ReportAnnotations -> BaselineStatus -> Maybe ExitStatus -> [MutantStatus] -> [(Text, FilePath)] -> [[(Text, MutantStatus)]] -> ByteString
reportWithAnnotations values annotations baseline failure statuses suites runs =
    encodeReportWithAnnotations
        annotations
        baseline
        (Map.mapMaybe sourceText (Map.fromList [(fixtureLayout values, layoutSource), (fixtureOther values, otherSource)]))
        failure
        Map.empty
        (Map.fromList (zip (fixtureIds values) (map Map.fromList runs)))
        ( Report
            ( Map.fromList
                [ ( identifier
                  , SuiteRecord
                        (cabalSpelling root executable)
                        root
                        ( Map.fromList
                            [ ("HASKELL_DIST_DIR", SetTo (Text.pack (root </> "dist-infector/build/layout-0")))
                            , ("LANG", Removed)
                            , ("PATH", composedOf (AddedSegment (Text.pack (root </> "dist-infector/bin")) :| [InheritedValue]))
                            ]
                        )
                  )
                | (identifier, executable) <- suites
                ]
            )
            ( Map.fromList
                [ (fixtureLayout values, [ReportedMutant record status | (record, status) <- sortOn (mutantRecordId (fixtureLayout values) . fst) (zip (map fst (fixtureRecords values)) statuses)])
                , (fixtureOther values, [])
                ]
            )
        )
