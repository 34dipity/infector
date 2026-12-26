{-# LANGUAGE OverloadedStrings #-}

{- | Written forms that the traversal enters below a negation or a pragma, and notations that it lists as skipped regions.
The fixtures import the @template-haskell@ package, which a session exposes on request alone.
The last cases pin the one module that decides about each shape, and each of its decisions.
Those that read the sources of the library @ghc-api@ find them in the package directory, where cabal runs the suite.
-}
module SkippedFormTests (skippedFormTests) where

import Control.Monad (filterM)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isAlphaNum)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Harness.Session (Harness, Optimisation (O0, O1), PluginUse (WithPlugin), compileWithPackages)
import Harness.Workspace (withWorkspace)
import Infector.Ghc.ExpressionForm (
    ChildlessShape (ApplicativeStatement, ArrowProcedure, Hole, Literal, MultiWayIfWithoutAlternatives, OverloadedLiteral, ParallelStatementWithoutBlocks, RecordSelector, RecursiveStatement, TypedSplice, UntypedQuote),
    EnclosingShape (BinaryTick, Negation, Pragma, StaticPointer, Tick, TypedQuote, UnboxedSum),
    Omission (PassOver, Skip),
    Treatment (Enter, Omit),
    omission,
    treatment,
 )
import Infector.Protocol.Manifest (SkipReason (ArrowNotation, StaticForm, TemplateQuote), SkippedRegion (SkippedRegion), parseSkipReason, renderSkipReason)
import Outcomes (assertCompiled)
import PluginSessions (filesBelow, interfaceOf, manifestSuffix)
import SwitchBuilds (activeEnvironment, instrumentedRequest, moduleManifestSkipping, plainRequest, printing, programSession, runProgram, siteId)
import SwitchPrograms (
    Occurrence (Occurrence),
    Program (Program, programBaseline, programDirectory, programModules),
    Site (Site),
    Variant (PlusToMinus),
    activeLines,
    mutantRecord,
    occurrenceSpan,
    operatorAt,
 )
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))

skippedFormTests :: Harness -> TestTree
skippedFormTests harness =
    testGroup
        "skipped forms"
        [ testCase "prints the lines of the notations program without the plugin" . withWorkspace $ \workspace -> do
            present <- filterM (doesFileExist . (programDirectory notations </>)) (programModules notations)
            present @?= programModules notations
            compileWithPackages ["template-haskell"] harness (plainRequest workspace O0 notations) >>= assertCompiled
            run <- runProgram workspace []
            run @?= printing (programBaseline notations)
        , testCase "switches the plus sign below a negation and below a pragma" (switchesEnclosed harness O0)
        , testCase "switches the plus sign below either form with optimisation" (switchesEnclosed harness O1)
        , testCase "lists an unexpanded do block as a skipped region beside the enclosed plus signs" . withWorkspace $ \workspace -> do
            session <- programSession workspace notations (programModules notations)
            result <- compileWithPackages ["template-haskell"] harness (instrumentedRequest WithPlugin workspace O0 notations session)
            assertCompiled result
            mutants <- traverse mutantRecord enclosedPluses
            regions <- skippedAs "applicative-do" (Occurrence "Main.hs" 15 10 55 "do { a <- Just 3; b <- Just 4; pure (a + b) }")
            expected <- moduleManifestSkipping workspace session notations "Main" "Main.hs" mutants [] regions
            written <- ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "Main"
            written @?= expected
        , testCase "lists arrow notation, a quote, and a static form as skipped regions without a candidate" . withWorkspace $ \workspace -> do
            session <- programSession workspace notations (programModules notations)
            result <- compileWithPackages ["template-haskell"] harness (instrumentedRequest WithPlugin workspace O0 notations session)
            assertCompiled result
            regions <-
                concat
                    <$> sequence
                        [ skippedAs "arrow" (Occurrence "Notations.hs" 12 11 37 "proc n -> returnA -< n + 1")
                        , skippedAs "quote" (Occurrence "Notations.hs" 15 10 26 "[|1 + 2 :: Int|]")
                        , skippedAs "static" (Occurrence "Notations.hs" 18 10 24 "static (3 + 4)")
                        ]
            expected <- moduleManifestSkipping workspace session notations "Notations" "Notations.hs" [] [] regions
            written <- ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "Notations"
            written @?= expected
        , testCase "declares the decisions about both kinds of shape in one module below ghc-api" $ do
            files <- filesBelow "ghc-api"
            declaring <- traverse (\signature -> filterM (declares signature) files) ["omission ::", "treatment ::"]
            declaring @?= replicate 2 ["ghc-api/shared/Infector/Ghc/ExpressionForm.hs"]
        , testCase "decides for each shape without a child whether the traversal passes over it or skips it" $
            [(shape, omission shape) | shape <- [minBound .. maxBound]] @?= shapeOmissions
        , testCase "decides for each shape around an expression whether the traversal enters it, passes over it, or skips it" $
            [(shape, treatment shape) | shape <- [minBound .. maxBound]] @?= shapeTreatments
        , testCase "names no treatment and no reason of a skip in the reading of GHC 9.14" (namesNoTreatment "ghc-9.14")
        , testCase "names no treatment and no reason of a skip in the reading of GHC 9.12" (namesNoTreatment "ghc-9.12")
        , testCase "names no treatment and no reason of a skip in the reading of GHC 9.10" (namesNoTreatment "ghc-9.10")
        ]

{- | The reading of a series names neither a treatment nor a reason of a skip, so a change of a decision edits 'omission' or 'treatment' alone.
A word of the module is a run of letters, digits, and underscores.
-}
namesNoTreatment :: FilePath -> Assertion
namesNoTreatment series = do
    source <- ByteString.readFile ("ghc-api" </> series </> "Infector/Ghc/Syntax.hs")
    let written = Char8.words (Char8.map (\character -> if isAlphaNum character || character == '_' then character else ' ') source)
    filter (`elem` written) treatmentNames @?= []

-- | The names that state a treatment: both declarations, their result types, the reason of a skip, and each constructor of the three types.
treatmentNames :: [ByteString.ByteString]
treatmentNames =
    map Char8.pack $
        ["omission", "treatment", "Omission", "Treatment", "SkipReason"]
            <> map (takeWhile (/= ' ')) (map show [Enter, Omit PassOver] <> map show [PassOver, Skip minBound])
            <> map show [minBound .. maxBound :: SkipReason]

-- | Each shape without a child with the omission that the shared declaration gives it, in the order of the shapes.
shapeOmissions :: [(ChildlessShape, Omission)]
shapeOmissions =
    [ (OverloadedLiteral, PassOver)
    , (Literal, PassOver)
    , (Hole, PassOver)
    , (RecordSelector, PassOver)
    , (TypedSplice, PassOver)
    , (MultiWayIfWithoutAlternatives, PassOver)
    , (UntypedQuote, Skip TemplateQuote)
    , (ArrowProcedure, Skip ArrowNotation)
    , (RecursiveStatement, PassOver)
    , (ApplicativeStatement, PassOver)
    , (ParallelStatementWithoutBlocks, PassOver)
    ]

-- | Each shape around an expression with the treatment that the shared declaration gives it, in the order of the shapes.
shapeTreatments :: [(EnclosingShape, Treatment)]
shapeTreatments =
    [ (Tick, Omit PassOver)
    , (BinaryTick, Omit PassOver)
    , (UnboxedSum, Omit PassOver)
    , (Negation, Enter)
    , (Pragma, Enter)
    , (TypedQuote, Omit (Skip TemplateQuote))
    , (StaticPointer, Omit (Skip StaticForm))
    ]

-- | Whether a line of the file starts with this start of a top-level signature.
declares :: ByteString.ByteString -> FilePath -> IO Bool
declares signature path = any (signature `ByteString.isPrefixOf`) . Char8.lines <$> ByteString.readFile path

-- | Each plus sign below a negation or a pragma has a mutant, whose activation changes the line of that plus sign alone.
switchesEnclosed :: Harness -> Optimisation -> Assertion
switchesEnclosed harness optimisation = withWorkspace $ \workspace -> do
    session <- programSession workspace notations (programModules notations)
    compileWithPackages ["template-haskell"] harness (instrumentedRequest WithPlugin workspace optimisation notations session) >>= assertCompiled
    for_ enclosedPluses $ \site -> do
        mutant <- siteId site
        run <- runProgram workspace (activeEnvironment mutant)
        run @?= printing (activeLines notations site)

-- | The skipped region of the occurrence, with the reason that manifests spell as this code.
skippedAs :: Text -> Occurrence -> IO [SkippedRegion]
skippedAs code occurrence = do
    let reasons = toList (parseSkipReason code)
    map renderSkipReason reasons @?= [code]
    site <- occurrenceSpan occurrence
    pure (map (SkippedRegion site) reasons)

-- | A program with plus signs below a negation, a cost-center pragma, an unexpanded @do@ block, arrow notation, a quote, and a static form.
notations :: Program
notations = Program "fixtures/switch/notations" ["Main.hs", "Notations.hs"] ["negated: -7", "costed: 7", "paired: Just 7", "arrowed: 4", "shared: 7"]

-- | The plus signs that @Main@ holds below a negation and below a pragma, with the line that each switch changes.
enclosedPluses :: [Site]
enclosedPluses =
    [ Site "negated" PlusToMinus (operatorAt "Main.hs" PlusToMinus 9 19) ("negated" :| []) [(0, "negated: 1")]
    , Site "costed" PlusToMinus (operatorAt "Main.hs" PlusToMinus 12 34) ("costed" :| []) [(1, "costed: -1")]
    ]
