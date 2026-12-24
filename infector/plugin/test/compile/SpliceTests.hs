{-# LANGUAGE OverloadedStrings #-}

{- | Code that a splice or a quasi-quote generates, beside written code of the same module.
The fixtures import the @template-haskell@ package, which a session exposes on request alone.
-}
module SpliceTests (spliceTests) where

import Control.Monad (filterM)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Harness.Session (Harness, Optimisation (O0), PluginUse (WithPlugin), compileWithPackages)
import Harness.Workspace (withWorkspace)
import Infector.Protocol.Manifest (SkipReason (SpliceOutput), SkippedRegion (SkippedRegion))
import Outcomes (assertCompiled)
import PluginSessions (interfaceOf, manifestSuffix)
import SwitchBuilds (activeEnvironment, instrumentedRequest, moduleManifestSkipping, plainRequest, printing, programSession, runProgram, siteId)
import SwitchPrograms (Occurrence (Occurrence), Program (Program, programBaseline, programDirectory, programModules), Site (Site), Variant (Swap), activeLines, mutantRecord, occurrenceSpan)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

spliceTests :: Harness -> TestTree
spliceTests harness =
    testGroup
        "splices"
        [ testCase "prints the lines of the program without the plugin" . withWorkspace $ \workspace -> do
            present <- filterM (doesFileExist . (programDirectory splices </>)) (programModules splices)
            present @?= programModules splices
            compileWithPackages ["template-haskell"] harness (plainRequest workspace O0 splices) >>= assertCompiled
            run <- runProgram workspace []
            run @?= printing (programBaseline splices)
        , testCase "lists each splice as a skipped region and no candidate from its output" . withWorkspace $ \workspace -> do
            source <- ByteString.readFile (programDirectory splices </> "Main.hs")
            filter (ByteString.isPrefixOf "{-# ANN ") (Char8.lines source) @?= ["{-# ANN module \"an annotation beside the splices\" #-}"]
            session <- programSession workspace splices ["Main.hs"]
            result <- compileWithPackages ["template-haskell"] harness (instrumentedRequest WithPlugin workspace O0 splices session)
            assertCompiled result
            mutants <- traverse mutantRecord writtenConditions
            regions <- traverse (fmap (`SkippedRegion` SpliceOutput) . occurrenceSpan) spliceRuns
            expected <- moduleManifestSkipping workspace session splices "Main" "Main.hs" mutants [] regions
            written <- ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "Main"
            written @?= expected
        , testCase "switches each written condition beside the splices and changes its line alone" . withWorkspace $ \workspace -> do
            session <- programSession workspace splices ["Main.hs"]
            compileWithPackages ["template-haskell"] harness (instrumentedRequest WithPlugin workspace O0 splices session) >>= assertCompiled
            for_ writtenConditions $ \site -> do
                mutant <- siteId site
                run <- runProgram workspace (activeEnvironment mutant)
                run @?= printing (activeLines splices site)
        , testCase "lists no skipped region for an annotation pragma beside a written condition" . withWorkspace $ \workspace -> do
            present <- filterM (doesFileExist . (programDirectory annotations </>)) (programModules annotations)
            present @?= programModules annotations
            session <- programSession workspace annotations ["Main.hs"]
            result <- compileWithPackages [] harness (instrumentedRequest WithPlugin workspace O0 annotations session)
            assertCompiled result
            mutants <- traverse mutantRecord [annotatedCondition]
            expected <- moduleManifestSkipping workspace session annotations "Main" "Main.hs" mutants [] []
            written <- ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "Main"
            written @?= expected
            plain <- runProgram workspace []
            plain @?= printing (programBaseline annotations)
            mutant <- siteId annotatedCondition
            active <- runProgram workspace (activeEnvironment mutant)
            active @?= printing (activeLines annotations annotatedCondition)
        ]

-- | A program whose module @Main@ holds an annotation of the module and an annotation of a binding, and no splice.
annotations :: Program
annotations = Program "fixtures/switch/annotations" ["Main.hs"] ["annotated: 'a'"]

-- | The condition of the annotated binding, whose negation is the only mutant of the module.
annotatedCondition :: Site
annotatedCondition = Site "annotated" (Swap "condition-negation" "" "p" "not (p)") (Occurrence "Main.hs" 7 18 19 "p") ("annotated" :| []) [(0, "annotated: 'b'")]

-- | A program whose module @Main@ holds written conditions beside splices and a quasi-quote, which generate conditions and plus signs, above an annotation of the module.
splices :: Program
splices =
    Program
        "fixtures/switch/splices"
        ["Generators.hs", "Main.hs"]
        ["splice: 2", "quasi-quote: 2", "declaration splice: 2", "typed splice: 2", "untyped condition: 7", "typed condition: 7", "written: 'a'"]

{- | The conditions that the text of @Main@ holds, with the line that each negation changes.
A whole splice in the position of a condition is such a condition, since its negation applies @not@ to the splice.
-}
writtenConditions :: [Site]
writtenConditions =
    [ negated "untypedCondition" 20 25 "$(flag)" (4, "untyped condition: 0")
    , negated "typedCondition" 23 23 "$$(typedFlag)" (5, "typed condition: 0")
    , negated "written" 26 16 "p" (6, "written: 'b'")
    ]
  where
    negated :: Text -> Int -> Int -> Text -> (Int, String) -> Site
    negated binding line column text change =
        Site (Text.unpack binding) (Swap "condition-negation" "" text ("not (" <> text <> ")")) (Occurrence "Main.hs" line column (column + Text.length text) text) (binding :| []) [change]

-- | The expression that each splice of @Main@ ran, whose span GHC gives every node of the splice's output.
spliceRuns :: [Occurrence]
spliceRuns =
    [ Occurrence "Main.hs" 9 12 20 "(chosen)"
    , Occurrence "Main.hs" 12 18 27 "ignored|]"
    , Occurrence "Main.hs" 14 2 11 "(chooser)"
    , Occurrence "Main.hs" 17 11 24 "(typedChosen)"
    , Occurrence "Main.hs" 20 26 32 "(flag)"
    , Occurrence "Main.hs" 23 25 36 "(typedFlag)"
    ]
