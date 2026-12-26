{-# LANGUAGE OverloadedStrings #-}

{- | Candidates out of their place switch nothing.
Each program compiles with every module mutable, at @-O0@ and @-O1@.
A run with the id that a moved or preprocessed candidate would have as a mutant prints the program's baseline.
A run with the id of an accepted site of the same build changes that site's lines, so a plugin that switches nothing fails each case.
Ignore directives keep their written positions through preprocessing, literate code, and other characters.
-}
module PositionTests (positionTests) where

import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Harness.Session (CompileResult (resultOutcome), Diagnostic (diagnosticKind, diagnosticText), Harness, MessageKind (ErrorMessage, FatalMessage, WarningMessage), Optimisation (O0), Outcome (Compiled, NotCompiled), PluginUse (WithoutPlugin), compile)
import Harness.Workspace (Workspace (workspaceRoot), copyFixture, withWorkspace)
import ManifestTests (ExpectedDirective (ExpectedDirective), assertIgnoreDirectives)
import Outcomes (assertCompiled)
import PluginSessions (assertOnlyManifest, sessionPath, withPlugin)
import SwitchBuilds (activeEnvironment, buildInstrumented, buildWith, moduleManifest, printing, programSession, runProgram, siteId)
import SwitchPrograms (
    Occurrence,
    Program (Program, programBaseline, programDirectory, programModules),
    Site (Site),
    Variant (PlusToMinus),
    activeLines,
    collision,
    earlySite,
    keptSite,
    movedPlus,
    mutantIdFor,
    mutantRecord,
    operatorAt,
    preprocessed,
    preprocessedPluses,
 )
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase, (@?=))

positionTests :: Harness -> TestTree
positionTests harness =
    testGroup
        "positions"
        ( diagnosticsTest harness
            : acceptedLinesTest harness
            : ignoreDirectiveTests harness
                <> [ behaviourTest harness program occurrences control optimisation
                   | (program, occurrences, control) <- [(collision, [movedPlus], earlySite), (preprocessed, preprocessedPluses, keptSite)]
                   , optimisation <- [minBound .. maxBound]
                   ]
        )

-- | Ignore directives keep the positions of the written source through each form of input that GHC reads.
ignoreDirectiveTests :: Harness -> [TestTree]
ignoreDirectiveTests harness =
    [ testCase "honors the active ignore directive between preprocessor conditionals" $
        assertIgnoreDirectives
            harness
            O0
            "Ignored.hs"
            ( encodeUtf8 . Text.unlines $
                [ "{-# LANGUAGE CPP #-}"
                , "module Ignored where"
                , "first :: Int -> Int"
                , "#if 0"
                , "-- infector:ignore-next a disabled directive"
                , "#else"
                , "-- infector:ignore-next an active directive"
                , "#endif"
                , "first x = x + 1"
                , "second :: Int -> Int"
                , "#if 0"
                , "-- infector:ignore-binding another disabled directive"
                , "#endif"
                , "second x = x + 2"
                ]
            )
            [ExpectedDirective 7 1 "-- infector:ignore-next an active directive" "an active directive" [("arithmetic-operator", "plus-to-minus", 9, 13, "+", "-")]]
    , testCase "covers a whole binding in a preprocessed module with ignore-binding" $
        assertIgnoreDirectives
            harness
            O0
            "Ignored.hs"
            ( encodeUtf8 . Text.unlines $
                [ "{-# LANGUAGE CPP #-}"
                , "module Ignored where"
                , "#define LIMIT 3"
                , "first :: Int -> Bool"
                , "-- infector:ignore-binding a binding over two lines"
                , "first x ="
                , "  x + 1"
                , "    > 0"
                , "second :: Int -> Int"
                , "second x = x + LIMIT"
                ]
            )
            [ ExpectedDirective
                5
                1
                "-- infector:ignore-binding a binding over two lines"
                "a binding over two lines"
                [("arithmetic-operator", "plus-to-minus", 7, 5, "+", "-"), ("comparison-boundary", "greater-to-greater-equal", 8, 5, ">", ">="), ("comparison-negation", "greater-to-less-equal", 8, 5, ">", "<=")]
            ]
    , testCase "keeps a binding renumbered by a LINE pragma apart from earlier edits for ignore-binding" $
        assertIgnoreDirectives
            harness
            O0
            "Ignored.hs"
            ( encodeUtf8 . Text.unlines $
                [ "module Ignored where"
                , "first :: Int -> Int"
                , "first x = x + 1"
                , "{-# LINE 1 \"Ignored.hs\" #-}"
                , "second :: Int -> Int"
                , "-- infector:ignore-binding a renumbered binding"
                , "second x = x + 2"
                ]
            )
            [ExpectedDirective 6 1 "-- infector:ignore-binding a renumbered binding" "a renumbered binding" []]
    , testCase "honors an ignore directive in literate code and not in its prose" $
        assertIgnoreDirectives
            harness
            O0
            "Ignored.lhs"
            ( encodeUtf8 . Text.unlines $
                [ "The prose -- infector:ignore-next stays prose"
                , "-- infector:ignore-next is prose as well"
                , ""
                , "> module Ignored where"
                , "> first :: Int -> Int"
                , ">   -- infector:ignore-next a bird track"
                , "> first x = x + 1"
                ]
            )
            [ExpectedDirective 6 5 "-- infector:ignore-next a bird track" "a bird track" [("arithmetic-operator", "plus-to-minus", 7, 15, "+", "-")]]
    , testCase "places ignore directives after a byte order mark, tabs, wide characters, and carriage returns" $
        assertIgnoreDirectives
            harness
            O0
            "Ignored.hs"
            ( encodeUtf8 . (Text.singleton '\xFEFF' <>) . Text.concat . map (<> "\r\n") $
                [ "module Ignored where"
                , "first :: Int -> Int"
                , "\t-- infector:ignore-next \x00F6 is unspecified"
                , "first x = length \"\x00F6\" + x"
                , "second :: Int -> Int"
                , "-- infector:ignore-binding the binding after \x1F600"
                , "second x = x + length \"\x1F600\""
                , "third :: Int -> Int"
                , "third x = x - 1"
                ]
            )
            [ ExpectedDirective 3 9 "-- infector:ignore-next \x00F6 is unspecified" "\x00F6 is unspecified" [("arithmetic-operator", "plus-to-minus", 4, 22, "+", "-")]
            , ExpectedDirective 6 1 "-- infector:ignore-binding the binding after \x1F600" "the binding after \x1F600" [("arithmetic-operator", "plus-to-minus", 7, 14, "+", "-")]
            ]
    ]

diagnosticsTest :: Harness -> TestTree
diagnosticsTest harness =
    testCase "reports the plain compiler diagnostics when a preprocessed replacement fails" . withWorkspace $ \plain -> do
        directory <- copyFixture plain (programDirectory preprocessed)
        appendFile (directory </> "Macro.hs") "\n#warning source-warning-control\n"
        let program = preprocessed{programDirectory = directory}
            mutable = programModules program
        (baseline, _) <- buildWith (\_ _ -> WithoutPlugin) harness plain O0 program mutable
        let expected = diagnostics baseline
        assertBool (show expected) (any (isInfixOf "source-warning-control" . diagnosticText) expected)
        withWorkspace $ \instrumented -> do
            (result, _) <- buildInstrumented harness instrumented O0 program mutable
            diagnostics result @?= expected
  where
    diagnostics result = case resultOutcome result of
        Compiled messages -> filter (\message -> diagnosticKind message `elem` [WarningMessage, ErrorMessage, FatalMessage]) messages
        NotCompiled messages -> messages

-- | The benchmark @compile-budget@ counts on this result for its module under the C preprocessor, which holds more functions of the same form.
acceptedLinesTest :: Harness -> TestTree
acceptedLinesTest harness =
    testCase "lists one accepted mutant on the line of each of 20 plus signs under the C preprocessor and rejects none" . withWorkspace $ \workspace -> do
        let program = Program (workspaceRoot workspace) ["Sites.hs"] []
            names = ["f" <> show index | index <- [1 .. 20 :: Int]]
            sites = [Site name PlusToMinus (operatorAt "Sites.hs" PlusToMinus line (length name + 8)) (Text.pack name :| []) [] | (name, line) <- zip names [4, 6 ..]]
        writeFile (programDirectory program </> "Sites.hs") (unlines (["{-# LANGUAGE CPP #-}", "module Sites where"] <> concat [[name <> " :: Int -> Int", name <> " x = x + 1"] | name <- names]))
        session <- programSession workspace program (programModules program)
        result <- compile harness (withPlugin workspace O0 [sessionPath session] [programDirectory program </> "Sites.hs"])
        assertCompiled result
        mutants <- traverse mutantRecord sites
        expected <- moduleManifest workspace session program "Sites" "Sites.hs" mutants []
        assertOnlyManifest workspace result "Sites" expected

behaviourTest :: Harness -> Program -> [Occurrence] -> Site -> Optimisation -> TestTree
behaviourTest harness program occurrences control optimisation =
    testCase ("switches no candidate out of its place, while an accepted site switches, for " <> programDirectory program <> " at " <> show optimisation)
        . withWorkspace
        $ \workspace -> do
            _ <- buildInstrumented harness workspace optimisation program (programModules program)
            for_ occurrences $ \occurrence -> do
                mutant <- mutantIdFor PlusToMinus occurrence
                run <- runProgram workspace (activeEnvironment mutant)
                assertEqual ("the run with the id that the plus sign at " <> show occurrence <> " would have") (printing (programBaseline program)) run
            mutant <- siteId control
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (activeLines program control)
