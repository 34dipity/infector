{-# LANGUAGE OverloadedStrings #-}

{- | Failures that the plugin absorbs while it inspects a mutable module: the module compiles unchanged, and its manifest records @internal-error@.
A helper plugin removes or changes a copy of the absorbed fixture's source file after GHC hashed it and before the plugin reads the file again.
In the third case, the test appends a comment that isn't UTF-8 before the session starts, and GHC 9.14.1 compiles such a comment.
-}
module AbsorbedFailureTests (absorbedFailureTests) where

import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.Kind (Type)
import GHC.Builtin.Names (ioTyConName)
import GHC.Builtin.Types (boolTy, stringTy)
import GHC.Builtin.Types.Prim (alphaTy, alphaTyVar)
import GHC.Core.TyCon (TyCon)
import GHC.Core.Type (mkSpecForAllTys, mkTyConApp, mkVisFunTyMany)
import GHC.Core.Type qualified as Core
import GHC.Driver.Plugins (Plugin (typeCheckResultAction), defaultPlugin)
import GHC.Iface.Env (lookupOrig)
import GHC.Tc.Types (TcM)
import GHC.Tc.Utils.Env (tcLookupId, tcLookupTyCon)
import GHC.Tc.Utils.Monad (updateEps_)
import GHC.Types.Id (mkVanillaGlobal)
import GHC.Types.Name.Occurrence (mkVarOcc)
import GHC.Types.TyThing (TyThing (AnId))
import GHC.Types.TypeEnv (extendTypeEnv)
import GHC.Unit.External (ExternalPackageState (eps_PTE))
import GHC.Unit.Types (ghcInternalUnit, mkModule)
import Harness.Observation (Observation, comparisonDeadline, firstDifference, observeRun)
import Harness.Session (CompileResult (resultOutcome), Diagnostic (diagnosticText), Harness, Optimisation (O0), Outcome (Compiled, NotCompiled), PluginUse (WithHelper, WithPlugin), compile)
import Harness.SourceChange (SourceChange (AppendToSource, RemoveSource), changingSource)
import Harness.Workspace (Workspace (workspaceOutput), copyFixture, withWorkspace)
import Infector.Protocol.Manifest (ModuleOutcome (InternalError))
import Language.Haskell.Syntax.Module.Name (mkModuleName)
import PluginSessions (interfaceOf, manifestOf, manifestSuffix, manifestsBelow)
import SwitchBuilds (activeEnvironment, buildInstrumented, buildPlain, buildWith, executableIn, instrumentedRequest, programSession)
import SwitchPrograms (
    Occurrence,
    Program (programDirectory),
    Site (siteOccurrence),
    Variant (PlusToMinus),
    absorbed,
    absorbedSite,
    mutantIdFor,
    unrepresentable,
    zeroLineNeighbours,
 )
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

absorbedFailureTests :: Harness -> TestTree
absorbedFailureTests harness =
    testGroup "absorbed failures" $
        [ absorbedTest harness optimisation description breakage
        | (description, breakage) <-
            [ ("when it can't read the source file again", afterHashing RemoveSource)
            , ("when the digest of the source file's bytes differs from the source hash", afterHashing (AppendToSource (Char8.pack "-- changed\n")))
            , ("when the source file isn't UTF-8 in a comment that GHC accepts", notUtf8)
            ]
        , optimisation <- [minBound .. maxBound]
        ]
            <> [unrepresentableTest harness optimisation | optimisation <- [minBound .. maxBound]]
            <> [ testCase "compiles the module unchanged and records internal-error when the Core of the probe is ill-typed" (void (absorbedProbe harness retypedLookup))
               , testCase "compiles the module unchanged and records internal-error when the Core of the probe has another type than its binder" $ do
                    written <- absorbedProbe harness retypedUnsafePerformIO
                    ByteString.isInfixOf "has the type Addr# -> String, and the binder has the type Addr# -> Bool" written @?= True
               ]

{- | The session compiles the absorbed fixture after a helper that changes the type of an entity that the probe uses, and the compilation succeeds.
The manifest is to record @internal-error@, and the executable is to behave like the build without the plugin.
The action gives the manifest that the plugin wrote.
-}
absorbedProbe :: Harness -> Plugin -> IO ByteString
absorbedProbe harness helper = withWorkspace $ \plainWorkspace -> withWorkspace $ \workspace -> do
    buildPlain harness plainWorkspace O0 absorbed
    source <- ByteString.readFile (programDirectory absorbed </> "Absorbed.hs")
    session <- programSession workspace absorbed ["Absorbed.hs"]
    result <- compile harness (instrumentedRequest (WithHelper helper) workspace O0 absorbed session)
    failures result @?= []
    written <- ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "Absorbed"
    expected <- manifestOf workspace session "Absorbed" source "Absorbed.hs" (InternalError "")
    assertInternalError expected written
    assertPlainBehaviour plainWorkspace workspace [siteOccurrence absorbedSite]
    pure written

-- | The first line of each message of a compilation that failed, and nothing for one that succeeded.
failures :: CompileResult -> [String]
failures result = case resultOutcome result of
    Compiled _ -> []
    NotCompiled messages -> map (takeWhile (/= '\n') . diagnosticText) messages

{- | A helper plugin that gives @lookupEnv@ the type @String -> IO Bool@.
The probe that the plugin under test builds then binds a @Bool@ where it expects what @lookupEnv@ gives, so its Core is ill-typed.
-}
retypedLookup :: Plugin
retypedLookup = retyped "GHC.Internal.System.Environment" "lookupEnv" (\io -> mkVisFunTyMany stringTy (mkTyConApp io [boolTy]))

{- | A helper plugin that gives @unsafePerformIO@ the type @IO a -> String@.
The probe then is consistent Core of the type @Addr# -> String@, which Core Lint accepts, under a binder of the type @Addr# -> Bool@.
-}
retypedUnsafePerformIO :: Plugin
retypedUnsafePerformIO = retyped "GHC.Internal.IO.Unsafe" "unsafePerformIO" (\io -> mkSpecForAllTys [alphaTyVar] (mkVisFunTyMany (mkTyConApp io [alphaTy]) stringTy))

{- | A helper plugin that gives an entity of @ghc-internal@ another type, built from the type constructor of @IO@, in the session's table of imported entities.
The helper looks the entity up before it replaces the entry, so that no later load of the interface restores the entry.
-}
retyped :: String -> String -> (TyCon -> Core.Type) -> Plugin
retyped home entity typed = defaultPlugin{typeCheckResultAction = \_ _ env -> env <$ retype}
  where
    retype :: TcM ()
    retype = do
        name <- lookupOrig (mkModule ghcInternalUnit (mkModuleName home)) (mkVarOcc entity)
        io <- tcLookupTyCon ioTyConName
        _ <- tcLookupId name
        updateEps_ (\eps -> eps{eps_PTE = extendTypeEnv (eps_PTE eps) (AnId (mkVanillaGlobal name (typed io)))})

-- | How a test breaks the source file of its copy of the fixture.
type Breakage :: Type
data Breakage = Breakage
    { breakBeforeSession :: FilePath -> IO ()
    -- ^ What the test does to the file before the session starts, so that the source hash covers the result.
    , registerPlugin :: Plugin -> [String] -> PluginUse
    -- ^ How the session registers the plugin, alone or after a helper that changes the file after GHC hashed it.
    }

-- | A helper changes the file after GHC hashed it, and the file stays as the fixture holds it before the session.
afterHashing :: SourceChange -> Breakage
afterHashing change = Breakage{breakBeforeSession = const (pure ()), registerPlugin = WithHelper (changingSource "Absorbed" change)}

-- | The test appends a line comment that holds the byte 0xFF, which no UTF-8 text holds, before the session starts.
notUtf8 :: Breakage
notUtf8 = Breakage{breakBeforeSession = \source -> ByteString.appendFile source (ByteString.pack [0x2D, 0x2D, 0x20, 0xFF, 0x0A]), registerPlugin = WithPlugin}

{- | The session compiles a copy of the absorbed fixture, whose source file the breakage changes, and the compilation succeeds.
The one manifest is to record @internal-error@ with the source hash of the bytes that GHC read, and the executable is to behave like the build without the plugin.
That includes a run with the id that the fixture's plus sign would have as a mutant.
-}
absorbedTest :: Harness -> Optimisation -> String -> Breakage -> TestTree
absorbedTest harness optimisation description breakage =
    testCase ("compiles the module unchanged and records internal-error " <> description <> ", at " <> show optimisation) . withWorkspace $ \plainWorkspace -> withWorkspace $ \workspace -> do
        buildPlain harness plainWorkspace optimisation absorbed
        copy <- copyFixture workspace (programDirectory absorbed)
        breakBeforeSession breakage (copy </> "Absorbed.hs")
        source <- ByteString.readFile (copy </> "Absorbed.hs")
        (result, session) <- buildWith (registerPlugin breakage) harness workspace optimisation absorbed{programDirectory = copy} ["Absorbed.hs"]
        interface <- interfaceOf result "Absorbed"
        manifests <- manifestsBelow (workspaceOutput workspace)
        manifests @?= [interface <> manifestSuffix]
        written <- ByteString.readFile (interface <> manifestSuffix)
        expected <- manifestOf workspace session "Absorbed" source "Absorbed.hs" (InternalError "")
        assertInternalError expected written
        assertPlainBehaviour plainWorkspace workspace [siteOccurrence absorbedSite]

{- | The session compiles the program whose middle plus sign GHC reports at line 0, which no source span can hold, and the compilation succeeds.
The plugin meets that candidate after it has switched an acceptable one, before or after it, in either order of the traversal.
The one manifest is to record @internal-error@, and the executable is to behave like the build without the plugin.
That includes runs with the ids that the two acceptable plus signs would have as mutants, so the plugin drops the switches that it made before the failure.
-}
unrepresentableTest :: Harness -> Optimisation -> TestTree
unrepresentableTest harness optimisation =
    testCase ("compiles the module unchanged and records internal-error when a later span holds line 0, at " <> show optimisation) . withWorkspace $ \plainWorkspace -> withWorkspace $ \workspace -> do
        buildPlain harness plainWorkspace optimisation unrepresentable
        source <- ByteString.readFile (programDirectory unrepresentable </> "ZeroLine.hs")
        (result, session) <- buildInstrumented harness workspace optimisation unrepresentable ["ZeroLine.hs"]
        interface <- interfaceOf result "ZeroLine"
        manifests <- manifestsBelow (workspaceOutput workspace)
        manifests @?= [interface <> manifestSuffix]
        written <- ByteString.readFile (interface <> manifestSuffix)
        expected <- manifestOf workspace session "ZeroLine" source "ZeroLine.hs" (InternalError "")
        assertInternalError expected written
        assertPlainBehaviour plainWorkspace workspace zeroLineNeighbours

{- | Expects the written manifest to equal the expected one, which has an empty detail, in every byte outside the detail's value.
The detail must be nonempty and fit on its line, because it renders the exception, whose wording the contract doesn't fix.
The comparison thus covers the schema, the plugin, the session, the unit, the module, the source path and hash, the status, and the absence of every collection.
-}
assertInternalError :: ByteString -> ByteString -> Assertion
assertInternalError expected written = do
    opening <- maybe (assertFailure "the expected manifest doesn't end with an empty detail") pure (ByteString.stripSuffix closing expected)
    ByteString.take (ByteString.length opening) written @?= opening
    ByteString.drop (ByteString.length written - ByteString.length closing) written @?= closing
    let detail = ByteString.drop (ByteString.length opening) (ByteString.take (ByteString.length written - ByteString.length closing) written)
    assertBool ("expected a nonempty detail on one line, but the detail is " <> show detail) (not (ByteString.null detail) && ByteString.notElem 0x0A detail)
  where
    closing :: ByteString
    closing = "\x22\n}\n"

{- | Expects the oracle to find no difference between the run of the plain executable and each run of the instrumented one.
The instrumented executable runs without a variable and with each id that a plus-to-minus mutant would have at these plus signs.
-}
assertPlainBehaviour :: Workspace -> Workspace -> [Occurrence] -> Assertion
assertPlainBehaviour plainWorkspace workspace occurrences = do
    plain <- observe plainWorkspace []
    instrumented <- observe workspace []
    assertEqual "the first difference of the plain run and the instrumented run" Nothing (firstDifference plain instrumented)
    for_ occurrences $ \occurrence -> do
        mutant <- mutantIdFor PlusToMinus occurrence
        active <- observe workspace (activeEnvironment mutant)
        assertEqual ("the first difference of the plain run and the run with the id of the plus sign at " <> show occurrence) Nothing (firstDifference plain active)
  where
    observe :: Workspace -> [(String, String)] -> IO Observation
    observe built = observeRun comparisonDeadline (executableIn built) []
