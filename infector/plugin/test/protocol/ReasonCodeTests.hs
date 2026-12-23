{-# LANGUAGE OverloadedStrings #-}

-- | The codes of rejection reasons and skip reasons, which every manifest carries as wire format, and their parsers.
module ReasonCodeTests (reasonCodeTests) where

import Data.Text (Text)
import Infector.Protocol.Manifest (
    RejectionReason (
        CoreLint,
        DesugarDiagnostic,
        ExpansionShapeUnrecognized,
        InsideSplice,
        LiteralWitnessUnrecognized,
        NoBindingId,
        OtherFile,
        PartialOccurrence,
        PatternMatchCoverage,
        ReplacementNotInScope,
        ReplacementReadsDifferently,
        ReplacementShadowed,
        SpanTextMismatch,
        TypeMismatch,
        ValidationException
    ),
    SkipReason (ArrowNotation, GeneratedCode, SpliceOutput, StaticForm, TemplateQuote, UnexpandedDo),
    parseRejectionReason,
    parseSkipReason,
    renderRejectionReason,
    renderSkipReason,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

reasonCodeTests :: TestTree
reasonCodeTests =
    testGroup
        "reason codes"
        [ spellingTests
        , parserTests
        ]

{- | The parsers invert the renderers and give nothing for any other text.
Each inversion is one assertion over every constructor, so a parser that knows only some codes fails it.
-}
parserTests :: TestTree
parserTests =
    testGroup
        "parsers"
        ( [ testCase "reads the code of every rejection reason as that reason" $
                [parseRejectionReason (renderRejectionReason reason) | reason <- [minBound .. maxBound]] @?= map Just [minBound .. maxBound]
          , testCase "reads the code of every skip reason as that reason" $
                [parseSkipReason (renderSkipReason reason) | reason <- [minBound .. maxBound]] @?= map Just [minBound .. maxBound]
          ]
            <> map noRejectionReason ["", "Core-Lint", "core-lint ", "splice", "section-minus-ambiguity"]
            <> map noSkipReason ["", "Splice", "splice ", "core-lint"]
        )
  where
    noRejectionReason :: Text -> TestTree
    noRejectionReason text =
        testCase ("gives no rejection reason for " <> show text) $
            parseRejectionReason text @?= Nothing

    noSkipReason :: Text -> TestTree
    noSkipReason text =
        testCase ("gives no skip reason for " <> show text) $
            parseSkipReason text @?= Nothing

-- | Each constructor beside its code, so a new constructor fails the table until it gets its code.
spellingTests :: TestTree
spellingTests =
    testGroup
        "spelling"
        [ testCase "renders every rejection reason as the code that manifests carry" $
            [(reason, renderRejectionReason reason) | reason <- [minBound .. maxBound]]
                @?= [ (ReplacementNotInScope, "replacement-not-in-scope")
                    , (ReplacementShadowed, "replacement-shadowed")
                    , (TypeMismatch, "type-mismatch")
                    , (CoreLint, "core-lint")
                    , (DesugarDiagnostic, "desugar-diagnostic")
                    , (InsideSplice, "inside-splice")
                    , (OtherFile, "other-file")
                    , (SpanTextMismatch, "span-text-mismatch")
                    , (LiteralWitnessUnrecognized, "literal-witness-unrecognized")
                    , (ReplacementReadsDifferently, "replacement-reads-differently")
                    , (NoBindingId, "no-binding-id")
                    , (PartialOccurrence, "partial-occurrence")
                    , (ExpansionShapeUnrecognized, "expansion-shape-unrecognized")
                    , (PatternMatchCoverage, "pattern-match-coverage")
                    , (ValidationException, "validation-exception")
                    ]
        , testCase "renders every skip reason as the code that manifests carry" $
            [(reason, renderSkipReason reason) | reason <- [minBound .. maxBound]]
                @?= [ (SpliceOutput, "splice")
                    , (TemplateQuote, "quote")
                    , (StaticForm, "static")
                    , (ArrowNotation, "arrow")
                    , (GeneratedCode, "generated")
                    , (UnexpandedDo, "applicative-do")
                    ]
        ]
