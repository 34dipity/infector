{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The mutants of a campaign from the manifests below the build directory.
Each reason for a manifest that isn't current has two examples: beside a current manifest, where it's ignored, and alone, where its file has no current manifest.
-}
module CampaignMutantsTests (campaignMutantsTests) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List (sortOn, zip4)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (PropertyT, cover, evalEither, evalMaybe, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.Campaign (CampaignInventory (certifiedMutants, certifiedPairs, runnableMutants), campaignCandidates, campaignInventory, campaignInventoryWithDirectives, campaignMutants)
import Infector.Core.CampaignFailure (
    CampaignFailure (ConflictingMutantId, DisagreeingManifests, MissingManifests, MixedPluginBuilds, ModuleInternalError),
 )
import Infector.Core.ManifestFile (decodeManifest)
import Infector.Protocol.BooleanProof (ProofInput (LocatedProof, PeerProof, ProofInput))
import Infector.Protocol.Digest (Digest, digestOf)
import Infector.Protocol.Manifest (
    IgnoreDirective (IgnoreDirective, directiveMutants, directiveReason, directiveSpan),
    Instrumentation (Instrumentation),
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (Instrumented, InternalError),
    MutantRecord (MutantRecord, mutantBoundaryOperand, mutantDeclarationPath, mutantOccurrences, mutantOperator, mutantOriginal, mutantReplacement, mutantSpan, mutantVariant),
    PluginIdentity (PluginIdentity),
    RejectedCandidate (RejectedCandidate, candidateDetail, candidateOperator, candidateOriginal, candidateReason, candidateReplacement, candidateSpan, candidateVariant),
    RejectionReason (PartialOccurrence, SpanTextMismatch),
    SourceFile (SourceFile),
    encodeManifest,
    mutantRecordId,
    withIgnoreDirectives,
    withProofInputs,
 )
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, SourceSpan, parseOperatorId, parseSourcePath, sourceSpan)
import Infector.Protocol.Path (parseAbsolutePath)
import Infector.Protocol.Session (Session, SessionDigest, encodeSession, session, sessionDigest)
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

campaignMutantsTests :: TestTree
campaignMutantsTests =
    testGroup
        "campaign mutants"
        [ localOption (mkTimeout 2000000) . testCase "checks both complete occurrence inventories in every unit before grouping" $ do
            fixture <- campaign
            let file = fixtureLayout fixture
                records = [fixtureFirst fixture, fixtureSecond fixture]
                keys = Map.fromList [(mutantRecordId file edit, [1 .. mutantOccurrences edit]) | edit <- records]
                (left, ls) = Map.findMin keys
                (right, rs) = Map.findMax keys
                witness l r = PeerProof right l r "%?!>0[4]uu" "%?l0[4]uu"
                installed terms = (layoutManifest fixture){manifestOutcome = withProofInputs (Instrumentation records [] []) (Map.singleton left terms)}
                check terms selected = (\inventory -> certifiedPairs inventory (digestOf "plugin build") selected) <$> campaignInventory (fixtureSession fixture) (fixtureHashes fixture) [("a", Just (installed [witness ls rs])), ("b", Just (installed terms){manifestUnit = "copy"}), ("other", Just (otherManifest fixture))]
            check [witness ls rs] (Map.keysSet keys) @?= Right (Set.singleton (left, right))
            check [] (Map.keysSet keys) @?= Right Set.empty
            check [witness (ls <> ls) rs] (Map.keysSet keys) @?= Right Set.empty
            check [witness ls (drop 1 rs)] (Map.keysSet keys) @?= Right Set.empty
            check [witness ls rs] (Set.singleton right) @?= Right Set.empty
            let self = PeerProof left ls ls "%?!>0[4]uu" "%?l0[4]uu"
                single = campaignInventory (fixtureSession fixture) (fixtureHashes fixture) [("a", Just (installed [self])), ("other", Just (otherManifest fixture))]
            (\inventory -> certifiedPairs inventory (digestOf "plugin build") (Map.keysSet keys)) <$> single @?= Right Set.empty
        , testCase "requires matching proofs in every unit with the switch" $ do
            fixture <- campaign
            let firstRecord = fixtureFirst fixture
                identifier = mutantRecordId (fixtureLayout fixture) firstRecord
                input = LocatedProof [1 .. mutantOccurrences firstRecord] "&00" "|00"
                records = Instrumentation [firstRecord, fixtureSecond fixture] [] []
                certified = (layoutManifest fixture){manifestOutcome = withProofInputs records (Map.singleton identifier [input])}
                selected = Set.singleton identifier
                check build ids other = (\inventory -> certifiedMutants inventory build ids) <$> campaignInventory (fixtureSession fixture) (fixtureHashes fixture) [("first", Just certified), ("second", Just other{manifestUnit = "other-unit"}), ("other", Just (otherManifest fixture))]
            check (digestOf "plugin build") selected certified @?= Right selected
            let counted = certified{manifestOutcome = withProofInputs records (Map.singleton identifier [ProofInput (mutantOccurrences firstRecord) "&00" "|00"])}
            check (digestOf "plugin build") selected counted @?= Right Set.empty
            check (digestOf "plugin build") Set.empty certified @?= Right Set.empty
            check (digestOf "different adapter") selected certified @?= Right Set.empty
            check (digestOf "plugin build") selected (layoutManifest fixture) @?= Right Set.empty
        , testCase "gives each mutable file its mutants by id, a file without mutants included" $ do
            fixture <- campaign
            mutants fixture [("/work/build/layout.infector.json", Just (layoutManifest fixture)), ("/work/build/other.infector.json", Just (otherManifest fixture))]
                @?= Right (expected fixture)
        , testCase "counts agreeing current manifests of one file once" $ do
            fixture <- campaign
            mutants fixture [("/work/build/a/layout.infector.json", Just (layoutManifest fixture)), ("/work/build/b/layout.infector.json", Just (layoutManifest fixture)), ("/work/build/other.infector.json", Just (otherManifest fixture))]
                @?= Right (expected fixture)
        , testCase "counts equal records with one id once" $ do
            fixture <- campaign
            let doubled = (layoutManifest fixture){manifestOutcome = instrumented [fixtureFirst fixture, fixtureSecond fixture, fixtureFirst fixture]}
            mutants fixture [("/work/build/layout.infector.json", Just doubled), ("/work/build/other.infector.json", Just (otherManifest fixture))] @?= Right (expected fixture)
        , testCase "reads a manifest in which a displaced candidate shares a mutant's span, and holds the mutant" $ do
            fixture <- campaign
            let sharing = (layoutManifest fixture){manifestOutcome = Instrumented (Instrumentation [fixtureFirst fixture, fixtureSecond fixture] [displacedAt (fixtureFirst fixture)] [])}
            decoded <- either (\failure -> assertFailure ("the reader refuses the manifest: " <> show failure)) pure (decodeManifest (encodeManifest sharing))
            decoded @?= sharing
            mutants fixture [("/work/build/layout.infector.json", Just decoded), ("/work/build/other.infector.json", Just (otherManifest fixture))]
                @?= Right (expected fixture)
        , testCase "refuses a mutable file without any manifest" $ do
            fixture <- campaign
            mutants fixture [("/work/build/layout.infector.json", Just (layoutManifest fixture))] @?= Left (MissingManifests ((fixtureOther fixture, []) :| []) [])
        , testCase "names both mutable files without a current manifest, each with its own stale manifest, in ascending order" $ do
            fixture <- campaign
            let stale :: Manifest -> Manifest
                stale manifest = manifest{manifestSession = foreignSession}
            mutants fixture [("/work/build/other.infector.json", Just (stale (otherManifest fixture))), ("/work/build/broken.infector.json", Nothing), ("/work/build/layout.infector.json", Just (stale (layoutManifest fixture)))]
                @?= Left (MissingManifests ((fixtureLayout fixture, ["/work/build/layout.infector.json"]) :| [(fixtureOther fixture, ["/work/build/other.infector.json"])]) ["/work/build/broken.infector.json"])
        , testGroup
            "manifests that aren't current"
            [ ignoredBeside "of another session" (\fixture -> (otherManifest fixture){manifestSession = foreignSession})
            , refusedAlone "of another session" (\fixture -> (otherManifest fixture){manifestSession = foreignSession}) True
            , ignoredBeside "of a changed source" (\fixture -> (otherManifest fixture){manifestSource = SourceFile (fixtureOther fixture) (digestOf "older")})
            , refusedAlone "of a changed source" (\fixture -> (otherManifest fixture){manifestSource = SourceFile (fixtureOther fixture) (digestOf "older")}) True
            , ignoredBeside "of a file that isn't mutable" (\fixture -> (otherManifest fixture){manifestSource = SourceFile (fixtureForeign fixture) (digestOf "other")})
            , refusedAlone "of a file that isn't mutable" (\fixture -> (otherManifest fixture){manifestSource = SourceFile (fixtureForeign fixture) (digestOf "other")}) False
            , testCase "ignores a manifest that doesn't decode beside a current manifest of every file" $ do
                fixture <- campaign
                mutants fixture (complete fixture <> [("/work/build/broken.infector.json", Nothing)]) @?= Right (expected fixture)
            , testCase "names a manifest that doesn't decode when a file has no current manifest" $ do
                fixture <- campaign
                mutants fixture [("/work/build/layout.infector.json", Just (layoutManifest fixture)), ("/work/build/broken.infector.json", Nothing)]
                    @?= Left (MissingManifests ((fixtureOther fixture, []) :| []) ["/work/build/broken.infector.json"])
            , testCase "names a file's manifest as stale when the file has no current hash" $ do
                fixture <- campaign
                campaignMutants (fixtureSession fixture) (Map.delete (fixtureOther fixture) (fixtureHashes fixture)) (complete fixture)
                    `expectingMutants` Left (MissingManifests ((fixtureOther fixture, ["/work/build/other.infector.json"]) :| []) [])
            ]
        , testCase "refuses a current manifest of a module on which the plugin failed, with its detail" $ do
            fixture <- campaign
            mutants fixture [("/work/build/layout.infector.json", Just (layoutManifest fixture){manifestOutcome = InternalError "panic"}), ("/work/build/other.infector.json", Just (otherManifest fixture))]
                @?= Left (ModuleInternalError (fixtureLayout fixture) "panic")
        , testCase "refuses current manifests from different builds of the plugin, naming them all" $ do
            fixture <- campaign
            mutants fixture [("/work/build/z/layout.infector.json", Just (layoutManifest fixture)), ("/work/build/a/other.infector.json", Just (otherManifest fixture){manifestPlugin = PluginIdentity "0" (digestOf "other build")})]
                @?= Left (MixedPluginBuilds ["/work/build/a/other.infector.json", "/work/build/z/layout.infector.json"])
        , testCase "refuses current manifests of one file that disagree on their outcome" $ do
            fixture <- campaign
            let fewer = (layoutManifest fixture){manifestOutcome = instrumented [fixtureFirst fixture]}
            mutants fixture [("/work/build/b/layout.infector.json", Just (layoutManifest fixture)), ("/work/build/a/layout.infector.json", Just fewer), ("/work/build/other.infector.json", Just (otherManifest fixture))]
                @?= Left (DisagreeingManifests (fixtureLayout fixture) ["/work/build/a/layout.infector.json", "/work/build/b/layout.infector.json"])
        , testCase "refuses different records with one id, which differ beside their key" $ do
            fixture <- campaign
            let twin = (fixtureFirst fixture){mutantOccurrences = 2}
            mutants fixture [("/work/build/layout.infector.json", Just (layoutManifest fixture){manifestOutcome = instrumented [fixtureFirst fixture, twin]}), ("/work/build/other.infector.json", Just (otherManifest fixture))]
                @?= Left (ConflictingMutantId (mutantRecordId (fixtureLayout fixture) (fixtureFirst fixture)))
        , testCase "keeps the refused occurrences supplied by agreeing units" $ do
            fixture <- campaign
            let path = fixtureLayout fixture
                repeated = replicate 2 (displacedAt (fixtureFirst fixture))
                repeatedManifest = (layoutManifest fixture){manifestOutcome = Instrumented (Instrumentation [] repeated [])}
                entries :: [(FilePath, Maybe Manifest)]
                entries = [("first.json", Just repeatedManifest), ("second.json", Just repeatedManifest{manifestUnit = "second"}), ("other.json", Just (otherManifest fixture))]
            fmap (Map.lookup path . snd) (campaignCandidates (fixtureSession fixture) (fixtureHashes fixture) entries) @?= Right (Just repeated)
        , testCase "keeps shared edits when another unit omits or refuses an edit" $ do
            fixture <- campaign
            let path = fixtureLayout fixture
                shared = fixtureFirst fixture
                partial = fixtureSecond fixture
                refusal = RejectedCandidate (mutantOperator partial) (mutantVariant partial) (mutantSpan partial) (mutantOriginal partial) (Just (mutantReplacement partial))
                otherUnit rejected = (layoutManifest fixture){manifestUnit = "test-copy", manifestOutcome = Instrumented (Instrumentation [shared] rejected [])}
                check rejected = do
                    let entries = ("test-copy.json", Just (otherUnit rejected)) : complete fixture
                        expectedRefusals = refusal PartialOccurrence "not instrumented in test-copy" : rejected
                        collect = campaignCandidates (fixtureSession fixture) (fixtureHashes fixture)
                    (accepted, refused) <- either (assertFailure . show) pure (collect entries)
                    Map.lookup path accepted @?= Just (Map.singleton (mutantRecordId path shared) shared)
                    Map.lookup path refused @?= Just expectedRefusals
                    collect (reverse entries) @?= collect entries
            check []
            check [refusal SpanTextMismatch "preprocessed"]
        , testProperty "merges the current manifests of generated files and ignores the manifests that aren't current" (property merging)
        , testCase "keeps a directive's edits only where every unit agrees on its span and reason" $ do
            fixture <- campaign
            (above, below) <- (,) <$> lineSpan 2 <*> lineSpan 6
            let path = fixtureLayout fixture
                firstId = mutantRecordId path (fixtureFirst fixture)
                secondId = mutantRecordId path (fixtureSecond fixture)
                directive site reason ids = IgnoreDirective site reason (Set.fromList ids)
                annotated unit outcome found = (layoutManifest fixture){manifestUnit = unit, manifestOutcome = withIgnoreDirectives found outcome}
                full = manifestOutcome (layoutManifest fixture)
                ties = directive above "Callers rule out ties."
                entries :: [(FilePath, Maybe Manifest)]
                entries =
                    [ ("a.json", Just (annotated "a" full [ties [firstId], ties [firstId], directive below "Either order." [secondId], directive below " \t" [secondId], directive below "Partial." [secondId]]))
                    , ("b.json", Just (annotated "b" (instrumented [fixtureFirst fixture]) [ties [firstId, secondId], directive below "Either order." [], directive below "Partial." [secondId]]))
                    , ("stale.json", Just (annotated "a" full [directive below "Elsewhere." [secondId]]){manifestSession = foreignSession})
                    , ("other.json", Just (otherManifest fixture))
                    ]
                reconciled = campaignInventoryWithDirectives (fixtureSession fixture) (fixtureHashes fixture) entries
            fmap snd reconciled @?= Right (Map.singleton path [ties [firstId], directive below " \t" [], directive below "Either order." [], directive below "Partial." []])
            fmap (Map.lookup path . runnableMutants . fst) reconciled @?= Right (Just (Map.singleton firstId (fixtureFirst fixture)))
            fmap snd (campaignInventoryWithDirectives (fixtureSession fixture) (fixtureHashes fixture) (complete fixture)) @?= Right Map.empty
        , testCase "leaves an installed edit active when a compiling unit omits or changes the matching directive" $ do
            fixture <- campaign
            above <- lineSpan 2
            below <- lineSpan 6
            let path = fixtureLayout fixture
                full = layoutManifest fixture
                key = mutantRecordId path (fixtureFirst fixture)
                agree = IgnoreDirective above "Either order." (Set.singleton key)
                blank = IgnoreDirective below " \t" (Set.singleton key)
                unit name entries = full{manifestUnit = name, manifestOutcome = withIgnoreDirectives entries (manifestOutcome full)}
                matches right =
                    let files :: [(FilePath, Maybe Manifest)]
                        files = [("a", Just (unit "a" [agree, blank])), ("b", Just (unit "b" right)), ("other", Just (otherManifest fixture))]
                     in fmap (foldMap (foldMap directiveMutants) . snd) (campaignInventoryWithDirectives (fixtureSession fixture) (fixtureHashes fixture) files)
            matches [agree, blank] @?= Right (Set.singleton key)
            matches [blank] @?= Right Set.empty
            matches [agree{directiveMutants = Set.empty}] @?= Right Set.empty
            matches [agree{directiveReason = "Another reason."}] @?= Right Set.empty
            matches [agree{directiveSpan = below}] @?= Right Set.empty
        , testCase "refuses one unit's manifests that disagree only on their directives" $ do
            fixture <- campaign
            site <- lineSpan 2
            let annotated = (layoutManifest fixture){manifestOutcome = withIgnoreDirectives [IgnoreDirective site "Either order." Set.empty] (manifestOutcome (layoutManifest fixture))}
            mutants fixture [("/work/build/b/layout.infector.json", Just (layoutManifest fixture)), ("/work/build/a/layout.infector.json", Just annotated), ("/work/build/other.infector.json", Just (otherManifest fixture))]
                @?= Left (DisagreeingManifests (fixtureLayout fixture) ["/work/build/a/layout.infector.json", "/work/build/b/layout.infector.json"])
        ]
  where
    ignoredBeside :: String -> (Fixture -> Manifest) -> TestTree
    ignoredBeside reason stale =
        testCase ("ignores a manifest " <> reason <> " beside a current one") $ do
            fixture <- campaign
            mutants fixture (complete fixture <> [("/work/build/stale.infector.json", Just (stale fixture))]) @?= Right (expected fixture)

    refusedAlone :: String -> (Fixture -> Manifest) -> Bool -> TestTree
    refusedAlone reason stale named =
        testCase ("refuses a file whose only manifest is " <> reason <> (if named then ", naming it as stale" else "")) $ do
            fixture <- campaign
            mutants fixture [("/work/build/layout.infector.json", Just (layoutManifest fixture)), ("/work/build/stale.infector.json", Just (stale fixture))]
                @?= Left (MissingManifests ((fixtureOther fixture, ["/work/build/stale.infector.json" | named]) :| []) [])

-- | The session, its files, their hashes, and the records of one campaign.
type Fixture :: Type
data Fixture = Fixture
    { fixtureSession :: Session
    , fixtureDigest :: SessionDigest
    , fixtureLayout :: SourcePath
    , fixtureOther :: SourcePath
    , fixtureForeign :: SourcePath
    , fixtureHashes :: Map SourcePath Digest
    , fixtureFirst :: MutantRecord
    , fixtureSecond :: MutantRecord
    }

-- | A campaign of two mutable files, @src/Layout.hs@ with two mutants and @src/Other.hs@ without any.
campaign :: IO Fixture
campaign = do
    root <- orFail "a root" (parseAbsolutePath "/work/layout")
    files <- traverse (orFail "a mutable file" . parseAbsolutePath) ["/work/layout/src/Layout.hs", "/work/layout/src/Other.hs"]
    campaignSession <- either (\rejection -> assertFailure ("expected a session, but got " <> show rejection)) pure (session root (Set.fromList files))
    layout <- sourcePath "src/Layout.hs"
    other <- sourcePath "src/Other.hs"
    notMutable <- sourcePath "src/Foreign.hs"
    firstRecord <- record 3 1
    secondRecord <- record 7 1
    pure
        Fixture
            { fixtureSession = campaignSession
            , fixtureDigest = sessionDigest (encodeSession campaignSession)
            , fixtureLayout = layout
            , fixtureOther = other
            , fixtureForeign = notMutable
            , fixtureHashes = Map.fromList [(layout, digestOf "layout"), (other, digestOf "other")]
            , fixtureFirst = firstRecord
            , fixtureSecond = secondRecord
            }

-- | The current manifest of @src/Layout.hs@ with its two mutants.
layoutManifest :: Fixture -> Manifest
layoutManifest fixture = manifestOf fixture (fixtureLayout fixture) "Layout" (digestOf "layout") (instrumented [fixtureFirst fixture, fixtureSecond fixture])

-- | The current manifest of @src/Other.hs@ without mutants.
otherManifest :: Fixture -> Manifest
otherManifest fixture = manifestOf fixture (fixtureOther fixture) "Other" (digestOf "other") (instrumented [])

manifestOf :: Fixture -> SourcePath -> Text -> Digest -> ModuleOutcome -> Manifest
manifestOf fixture path moduleName hash outcome =
    Manifest
        { manifestPlugin = PluginIdentity "0" (digestOf "plugin build")
        , manifestSession = fixtureDigest fixture
        , manifestUnit = "layout-0.1.0.0-inplace"
        , manifestModule = moduleName
        , manifestSource = SourceFile path hash
        , manifestOutcome = outcome
        }

-- | The current manifests of both files.
complete :: Fixture -> [(FilePath, Maybe Manifest)]
complete fixture = [("/work/build/layout.infector.json", Just (layoutManifest fixture)), ("/work/build/other.infector.json", Just (otherManifest fixture))]

-- | The mutants of the complete campaign as nested lists.
expected :: Fixture -> [(SourcePath, [(MutantId, MutantRecord)])]
expected fixture =
    [ (fixtureLayout fixture, sortOn fst [(mutantRecordId (fixtureLayout fixture) mutant, mutant) | mutant <- [fixtureFirst fixture, fixtureSecond fixture]])
    , (fixtureOther fixture, [])
    ]

-- | The mutants of the fixture's campaign with the fixture's hashes, as nested lists.
mutants :: Fixture -> [(FilePath, Maybe Manifest)] -> Either CampaignFailure [(SourcePath, [(MutantId, MutantRecord)])]
mutants fixture = fmap (Map.toList . fmap Map.toList) . campaignMutants (fixtureSession fixture) (fixtureHashes fixture)

expectingMutants :: Either CampaignFailure (Map SourcePath (Map MutantId MutantRecord)) -> Either CampaignFailure [(SourcePath, [(MutantId, MutantRecord)])] -> Assertion
expectingMutants result expectation = fmap (Map.toList . fmap Map.toList) result @?= expectation

instrumented :: [MutantRecord] -> ModuleOutcome
instrumented records = Instrumented (Instrumentation records [] [])

{- | The candidate that the plugin rejects as displaced at the mutant's span.
A line pragma that names the module's own file can report another occurrence there, which the plugin rejects while it keeps the mutant in its place.
-}
displacedAt :: MutantRecord -> RejectedCandidate
displacedAt mutant =
    RejectedCandidate
        { candidateOperator = mutantOperator mutant
        , candidateVariant = mutantVariant mutant
        , candidateSpan = mutantSpan mutant
        , candidateOriginal = mutantOriginal mutant
        , candidateReplacement = Nothing
        , candidateReason = SpanTextMismatch
        , candidateDetail = "displaced"
        }

-- | The span of a whole-line comment on this line.
lineSpan :: Int -> IO SourceSpan
lineSpan line = either (assertFailure . show) pure (sourceSpan line 1 line 40)

-- | A mutant of the operator @+@ on this line with this count of occurrences.
record :: Int -> Int -> IO MutantRecord
record line occurrences = do
    operator <- either (assertFailure . show) pure (parseOperatorId "arithmetic-operator")
    siteSpan <- either (assertFailure . show) pure (sourceSpan line 5 line 6)
    pure
        MutantRecord
            { mutantOperator = operator
            , mutantVariant = "plus-to-minus"
            , mutantSpan = siteSpan
            , mutantOriginal = "+"
            , mutantReplacement = "-"
            , mutantDeclarationPath = "layout" :| []
            , mutantOccurrences = occurrences
            , mutantBoundaryOperand = Nothing
            }

foreignSession :: SessionDigest
foreignSession = sessionDigest ("another session" :: ByteString)

sourcePath :: Text -> IO SourcePath
sourcePath path = either (\rejection -> assertFailure ("expected a source path, but got " <> show rejection)) pure (parseSourcePath path)

orFail :: String -> Maybe a -> IO a
orFail what = maybe (assertFailure ("expected " <> what)) pure

{- | Generated mutable files, each with up to three equal current manifests and up to three mutants, and manifests that aren't current beside them.
The result holds every file with exactly its mutants.
-}
merging :: PropertyT IO ()
merging = do
    count <- forAll (Gen.int (Range.linear 1 4))
    let names :: [String]
        names = ["src/M" <> show index <> ".hs" | index <- [0 .. count - 1]]
    paths <- traverse (evalEither . parseSourcePath . Text.pack) names
    root <- evalMaybe (parseAbsolutePath "/work/project")
    absolute <- traverse (evalMaybe . parseAbsolutePath . Text.pack . ("/work/project/" <>)) names
    campaignSession <- evalEither (session root (Set.fromList absolute))
    (firstPath, firstName) <- evalMaybe (listToMaybe (zip paths names))
    perFile <- forAll (Gen.list (Range.singleton count) ((,) <$> Gen.int (Range.linear 1 3) <*> Gen.subsequence [3, 5, 7]))
    noise <- forAll (Gen.list (Range.linear 0 4) Gen.enumBounded)
    cover 10 "a file has more than one current manifest" (any ((> 1) . fst) perFile)
    cover 10 "a manifest isn't current" (not (null noise))
    records <- traverse (traverse (evalEither . recordAt)) [fileLines | (_, fileLines) <- perFile]
    let digest :: SessionDigest
        digest = sessionDigest (encodeSession campaignSession)
        hashOf :: String -> Digest
        hashOf = digestOf . encodeUtf8 . Text.pack
        hashes :: Map SourcePath Digest
        hashes = Map.fromList [(path, hashOf name) | (path, name) <- zip paths names]
        manifestFor :: SourcePath -> String -> Digest -> SessionDigest -> [MutantRecord] -> Manifest
        manifestFor path name hash session' fileRecords =
            Manifest (PluginIdentity "0" (digestOf "plugin build")) session' "pkg-0-inplace" (Text.pack name) (SourceFile path hash) (instrumented fileRecords)
        current :: [(FilePath, Maybe Manifest)]
        current =
            [ ("/work/project/build/" <> show copy <> "/" <> name <> ".infector.json", Just (manifestFor path name (hashOf name) digest fileRecords))
            | (path, name, (copies, _), fileRecords) <- zip4 paths names perFile records
            , copy <- [1 .. copies]
            ]
        notCurrent :: [(FilePath, Maybe Manifest)]
        notCurrent =
            [ case reason of
                OfAnotherSession -> ("/work/project/build/stale-" <> show index <> ".infector.json", Just (manifestFor firstPath firstName (hashOf firstName) foreignSession []))
                OfAnOlderSource -> ("/work/project/build/stale-" <> show index <> ".infector.json", Just (manifestFor firstPath firstName (digestOf "older") digest []))
                Undecodable -> ("/work/project/build/broken-" <> show index <> ".infector.json", Nothing)
            | (index, reason) <- zip [0 :: Int ..] noise
            ]
    manifests <- forAll (Gen.shuffle (current <> notCurrent))
    fmap (Map.toList . fmap Map.toList) (campaignMutants campaignSession hashes manifests)
        === Right [(path, sortOn fst [(mutantRecordId path mutant, mutant) | mutant <- fileRecords]) | (path, fileRecords) <- sortOn fst (zip paths records)]

-- | Why a generated manifest isn't current.
type Noise :: Type
data Noise = OfAnotherSession | OfAnOlderSource | Undecodable
    deriving stock (Bounded, Enum, Eq, Show)

-- | The mutant of the operator @+@ on this line.
recordAt :: Int -> Either String MutantRecord
recordAt line = do
    operator <- first show (parseOperatorId "arithmetic-operator")
    siteSpan <- first show (sourceSpan line 5 line 6)
    Right (MutantRecord operator "plus-to-minus" siteSpan "+" "-" ("layout" :| []) 1 Nothing)
