{-# LANGUAGE OverloadedStrings #-}

module BooleanProofTests (booleanProofTests) where

import BooleanTermModel (Calculation (Compare, Quantity), Number (Literal, Minus, Plus, Slot), Path (Branch, Changed, Kept, Ordered, Tested), Predicate (Both, Complement, OneOf, Relate), Relation (AtLeast, AtMost, Equal, Greater, Less), Term (And, Input, Not, Or), agree, agreeOn, boundariesApart, calculated, destination, genCalculationPair, genNumberPair, genPair, genPathPair, integerNotation, literalBound, literalsOf, notation, otherDirection, pathNotation, quantity, scalarNotation, tokens)
import Control.Monad (forM, when)
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_, traverse_)
import Data.List (isSuffixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import GHC.Builtin.Types (falseDataCon, trueDataCon, trueDataConId)
import GHC.Core.ConLike (ConLike (RealDataCon))
import GHC.Data.FastString (fsLit)
import GHC.Hs (GhcTc, HsExpr (HsIf, HsVar, XExpr), LHsExpr, XXExprGhcTc (ConLikeTc))
import GHC.Parser.Annotation (HasAnnotation, noAnnSrcSpan)
import GHC.Types.SrcLoc (GenLocated (L), generatedSrcSpan, mkGeneralSrcSpan)
import GHC.Types.Var (varName)
import Harness.LibDir (compilerProcess, scriptProcess)
import Harness.Observation (Observation (Finished, PassedDeadline), observeRuns, probeDeadline)
import Harness.Workspace (Workspace (workspaceRoot), withWorkspace)
import Hedgehog (Property, cover, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Infector.Ghc.BooleanRegion (booleanRegion, regionInputs)
import Infector.Protocol.BooleanProof (ProofInput (LocatedProof, ProofInput), certifies)
import Infector.Protocol.MutantIdentity (parseMutantId)
import Language.Haskell.Syntax.Extension (noExtField)
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, getPermissions, listDirectory, makeAbsolute, setOwnerExecutable, setPermissions)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import System.Process (CreateProcess (cwd, env), readCreateProcess, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

{- | The tests of the Boolean proofs.
The test of the proof check reads the repository's proof sources, which a copy of the packages alone lacks, so the group holds that test only beside those sources.
-}
booleanProofTests :: IO TestTree
booleanProofTests = do
    audited <- doesFileExist (proofSources </> "Check.hs")
    pure (testGroup "Boolean proofs" (jointTest : referenceTest : [auditTest | audited] <> (testProperty "certifies two Boolean terms exactly when the reference evaluator equates them" kernelDecision : numericDecisions <> directTests)))

-- | The tests of the checker on the numeric notations: for each notation its examples, then its property.
numericDecisions :: [TestTree]
numericDecisions =
    [ scalarReferenceTest
    , testProperty "certifies two scalar terms exactly when the reference evaluator equates them" scalarDecision
    , integerReferenceTest
    , directionReferenceTest
    , testProperty "certifies no two integer terms that the reference evaluator separates" integerDecision
    , pathReferenceTest
    , addressReferenceTest
    , relationReferenceTest
    , testProperty "certifies no two guard paths that the reference evaluator separates" pathDecision
    , classifierReferenceTest
    ]

-- | The classifiers of the properties on notations whose class a reader sees.
classifierReferenceTest :: TestTree
classifierReferenceTest = testCase "classes two notations by their boundaries and a notation by its literals" $ do
    [boundariesApart "#<x[1]" after | after <- ["#lx[1]", "#<x[1]", "#>x[1]", "#lx[2]"]] @?= [True, False, False, False]
    [boundariesApart "%?g01?<01uuu" after | after <- ["%?>01?l01uuu", "%?g01?=01uuu"]] @?= [True, False]
    map literalsOf ["#<+x[-2][10]", "%Cc01uuu"] @?= [[-2, 10], []]

-- | Each relation of a guard path beside the condition that defines it through other relations.
relationReferenceTest :: TestTree
relationReferenceTest = testCase "equates each relation of a guard path with its definition through the others" $ do
    let relate relation = Relate relation (Slot 0) (Slot 1)
        definitions = [Complement (relate AtLeast), OneOf (relate Less) (relate Equal), Complement (relate AtMost), OneOf (relate Greater) (relate Equal), Both (relate AtMost) (relate AtLeast), OneOf (relate Less) (relate Greater)]
        relations = map (pathNotation . Tested . relate) [minBound .. maxBound]
        defined = map (pathNotation . Tested) definitions
    relations @?= ["%P<01", "%Pl01", "%P>01", "%Pg01", "%P=01", "%P/01"]
    [certifies 1 [LocatedProof [1] (Text.pack before) (Text.pack after)] | before <- relations, after <- defined] @?= [row == column | row <- [0 :: Int .. 5], column <- [0 .. 5]]

{- | The checker on the guard path notation and the reference evaluator, which gives each slot a failure and the integers from -3 to 3.
The checker certifies no two paths that the evaluator separates.
It decides two paths whose conditions all relate the first slot to the second as the evaluator does, since those slots take every order.
The evaluator separates two paths that reach ends of one mark at different places, so a pair of that kind shows a checker that merges two addresses.
-}
pathDecision :: Property
pathDecision = withTests 400 . property $ do
    single <- forAll Gen.bool
    (left, right) <- forAll (Gen.resize 7 (genPathPair single))
    let terms = map pathNotation [left, right]
        inside = all ((<= 64) . tokens) terms
        equated = inside && agreeOn [-3 .. 3] [0 .. 2] (destination left) (destination right)
        marked = agreeOn [-3 .. 3] [0 .. 2] (fmap snd . destination left) (fmap snd . destination right)
        edged = or (zipWith boundariesApart terms (drop 1 terms))
        certified = certifies 1 [LocatedProof [1] (Text.pack before) (Text.pack after) | [before, after] <- [terms]]
    cover 10 "different paths that the checker certifies" (certified && left /= right)
    cover 5 "paths over one pair of slots that the evaluator separates" (single && not equated)
    cover 3 "paths that differ in boundaries alone, which the evaluator separates" (inside && not equated && edged)
    cover 3 "paths that differ in boundaries alone, which the evaluator equates" (equated && edged)
    cover 3 "paths that the evaluator separates by the address of an end alone" (inside && not equated && marked)
    cover 15 "paths with a negative literal" (any (any (< 0) . literalsOf) terms)
    when (certified || single) (certified === equated)

-- | A change of a boundary below the branch of an order that decides it, and the same change at the root.
pathReferenceTest :: TestTree
pathReferenceTest = testCase "equates a boundary of a guard path under the order that decides it and separates it at the root" $ do
    let relate relation = Branch (Relate relation (Slot 0) (Slot 1)) Kept Changed
        under inner = Ordered (Slot 0) (Slot 1) inner Kept Kept
        pairs = [(under (relate AtMost), under (relate Less)), (relate AtMost, relate Less)]
        notations = [(pathNotation before, pathNotation after) | (before, after) <- pairs]
    notations @?= [("%Cc01?l01uvuu", "%Cc01?<01uvuu"), ("%?l01uv", "%?<01uv")]
    [agreeOn [0, 1] [0, 1] (destination before) (destination after) | (before, after) <- pairs] @?= [True, False]
    [certifies 1 [LocatedProof [1] (Text.pack before) (Text.pack after)] | (before, after) <- notations] @?= [True, False]

-- | Two pairs of paths whose every end is a kept expression: a boundary above a second condition, and an order beside a branch.
addressReferenceTest :: TestTree
addressReferenceTest = testCase "separates two guard paths that reach ends of one mark at different addresses" $ do
    let branch relation = Branch (Relate relation (Slot 0) (Slot 1))
        nested relation = branch relation (branch Greater Kept Kept) Kept
        pairs = [(nested Less, nested AtMost), (Ordered (Slot 0) (Slot 1) Kept Kept Kept, branch Less Kept Kept)]
        notations = [(pathNotation before, pathNotation after) | (before, after) <- pairs]
    notations @?= [("%?<01?>01uuu", "%?l01?>01uuu"), ("%Cc01uuu", "%?<01uu")]
    [agreeOn [0, 1] [0, 1] (fmap snd . destination before) (fmap snd . destination after) | (before, after) <- pairs] @?= [True, True]
    [agreeOn [0, 1] [0, 1] (destination before) (destination after) | (before, after) <- pairs] @?= [False, False]
    [certifies 1 [LocatedProof [1] (Text.pack before) (Text.pack after)] | (before, after) <- notations] @?= [False, False]

-- | A change of the boundary of a comparison, which moves the result only where an argument makes both sides equal.
integerReferenceTest :: TestTree
integerReferenceTest = testCase "equates a strict integer comparison with its inclusive form unless both sides can be equal" $ do
    let twice = Plus (Slot 0) (Slot 0)
        bounds = [(twice, Literal 1), (Slot 0, Literal 1), (Plus twice (Slot 0), Plus (Literal 2) (Literal (-5)))]
        pairs = [(Compare Less operand bound, Compare AtMost operand bound) | (operand, bound) <- bounds]
        notations = [(integerNotation before, integerNotation after) | (before, after) <- pairs]
    notations @?= [("#<+xx[1]", "#l+xx[1]"), ("#<x[1]", "#lx[1]"), ("#<++xxx+[2][-5]", "#l++xxx+[2][-5]")]
    [agreeOn [-2 .. 2] [0] (calculated before) (calculated after) | (before, after) <- pairs] @?= [True, False, False]
    [certifies 1 [LocatedProof [1] (Text.pack before) (Text.pack after)] | (before, after) <- notations] @?= [True, False, False]

{- | Comparisons of opposite directions over operands of equal value, which have the same result at every argument when both are strict or both inclusive.
A strict one differs from an inclusive one at every argument, so each row with the strict relation of a direction fails for a checker that reads that relation as the inclusive one.
-}
directionReferenceTest :: TestTree
directionReferenceTest = testCase "equates integer comparisons of opposite directions over equal operands when both are strict or both inclusive" $ do
    let operands = [(Slot 0, Slot 0), (Plus (Slot 0) (Literal 1), Plus (Literal 1) (Slot 0))]
        pairs = [(Compare lower left right, Compare upper left right) | (left, right) <- operands, lower <- [Less, AtMost], upper <- [Greater, AtLeast]]
        notations = [(integerNotation before, integerNotation after) | (before, after) <- pairs]
        expected = concat (replicate 2 [True, False, False, True])
    take 5 notations @?= [("#<xx", "#>xx"), ("#<xx", "#gxx"), ("#lxx", "#>xx"), ("#lxx", "#gxx"), ("#<+x[1]+[1]x", "#>+x[1]+[1]x")]
    [agreeOn [-2 .. 2] [0] (calculated before) (calculated after) | (before, after) <- pairs] @?= expected
    [certifies 1 [LocatedProof [1] (Text.pack before) (Text.pack after)] | (before, after) <- notations] @?= expected

{- | The checker on the integer notation and the reference evaluator.
The evaluator gives the argument a failure and every integer up to the sum of the literals, beyond which no comparison of two linear terms changes.
The checker decides two numbers, and two comparisons of the same operands, exactly as the evaluator does.
Two comparisons of opposite directions over operands of equal value show a checker that takes the strict relation of one direction for its inclusive one.
The generator gives such a pair in about 9 cases of 100, and in about 7 a pair with the same results that differs in the boundary alone.
-}
integerDecision :: Property
integerDecision = withTests 400 . property $ do
    (left, right) <- forAll (Gen.resize 8 genCalculationPair)
    let terms = map integerNotation [left, right]
        reach = literalBound * toInteger (sum (map tokens terms))
        equated = all ((<= 64) . tokens) terms && agreeOn [negate reach .. reach] [0] (calculated left) (calculated right)
        numbers = case (left, right) of
            (Quantity _, Quantity _) -> True
            _ -> False
        compared = case (left, right) of
            (Compare _ a b, Compare _ c d) -> (a, b) == (c, d)
            _ -> False
        opposed = case (left, right) of
            (Compare one a b, Compare other _ _) -> compared && other `elem` otherDirection one && agreeOn [0, 1] [0] (`quantity` a) (`quantity` b)
            _ -> False
        certified = certifies 1 [LocatedProof [1] (Text.pack before) (Text.pack after) | [before, after] <- [terms]]
    cover 10 "different calculations that the checker certifies" (certified && left /= right)
    cover 5 "comparisons of the same operands that the evaluator separates" (compared && not equated)
    cover 3 "comparisons of opposite directions over operands of equal value" opposed
    cover 2 "comparisons that differ in the boundary alone, which the evaluator equates" (equated && or (zipWith boundariesApart terms (drop 1 terms)))
    cover 40 "calculations with a negative literal" (any (any (< 0) . literalsOf) terms)
    when (certified || numbers || compared) (certified === equated)

{- | The evaluator of numbers on two pairs: a law that keeps the form and the order of the demands, and a swap of operands that changes which failure comes first.
The swap separates the sum of every two of the eight slots, which the generated terms of the properties don't reach.
-}
scalarReferenceTest :: TestTree
scalarReferenceTest = testCase "equates a scalar sum with a form that cancels and separates it from its swapped form" $ do
    let total = Plus (Slot 0) (Slot 1)
        others = [Minus (Plus total total) total, Plus (Slot 1) (Slot 0)]
    map (agreeOn [0, 1] [0, 1] (`quantity` total) . flip quantity) others @?= [True, False]
    map scalarNotation (total : others) @?= ["~+01", "~-++01+01+01", "~+10"]
    map (\after -> certifies 1 [LocatedProof [1] "~+01" (Text.pack (scalarNotation after))]) others @?= [True, False]
    let swaps = [(Plus (Slot one) (Slot other), Plus (Slot other) (Slot one), [one, other]) | one <- [0 .. 7], other <- [0 .. 7], one /= other]
        proves before after = certifies 1 [LocatedProof [1] (Text.pack (scalarNotation before)) (Text.pack (scalarNotation after))]
    [(agreeOn [0, 1] slots (`quantity` before) (`quantity` after), proves before after, proves before before) | (before, after, slots) <- swaps] @?= replicate 56 (False, False, True)

-- | The repository's proof sources, which stand beside the packages.
proofSources :: FilePath
proofSources = ".." </> ".." </> "proof"

{- | The proof check on a copy of the proof sources, with stand-ins for the container and the formatter.
The container's stand-in prints one closed context for each of the 24 audit commands, as Rocq does for the shipped sources.
The check accepts the shipped sources.
It refuses a copy whose extraction file audits one theorem twice in place of another, leaves one theorem out, or audits one theorem twice.
-}
auditTest :: TestTree
auditTest = testCase "refuses, under the compiler that built the suite, proof sources that swap, drop, or repeat an audited theorem" . withWorkspace $ \workspace -> do
    let root = workspaceRoot workspace
        tools = root </> "tools"
        extraction = root </> "proof" </> "Extract.v"
    script <- makeAbsolute (proofSources </> "Check.hs")
    traverse_ (createDirectoryIfMissing True) [tools, root </> "proof", root </> "infector" </> "plugin" </> "protocol" </> "Infector" </> "Protocol"]
    sources <- filter (".v" `isSuffixOf`) <$> listDirectory proofSources
    for_ sources $ \source -> copyFile (proofSources </> source) (root </> "proof" </> source)
    writeFile (root </> "audit") (unlines (replicate 24 "Closed under the global context" <> ["* Axioms: <none>", "module BooleanKernel where", "kernel = ()"]))
    for_ [("docker", "cat " <> (root </> "audit")), ("fourmolu", "cat")] $ \(tool, command) -> do
        writeFile (tools </> tool) ("#!/bin/sh\n" <> command <> "\n")
        setPermissions (tools </> tool) . setOwnerExecutable True =<< getPermissions (tools </> tool)
    environment <- getEnvironment
    let path = tools <> ":" <> fromMaybe "" (lookup "PATH" environment)
        check = do
            started <- scriptProcess script ["--write"]
            (code, _, _) <- readCreateProcessWithExitCode started{cwd = Just root, env = Just (("PATH", path) : filter ((/= "PATH") . fst) environment)} ""
            pure code
    shipped <- TextIO.readFile extraction
    let auditing commands = Text.replace "Print Assumptions equivalent_sound.\n" commands shipped
        copies = [shipped, auditing "Print Assumptions normal_correct.\n", auditing "", auditing (Text.replicate 2 "Print Assumptions equivalent_sound.\n")]
    codes <- forM copies $ \copy -> TextIO.writeFile extraction copy *> check
    codes @?= [ExitSuccess, ExitFailure 1, ExitFailure 1, ExitFailure 1]

-- | The reference evaluator on two pairs: a law that keeps the order of the demands, and a swap of operands that changes which failure comes first.
referenceTest :: TestTree
referenceTest = testCase "equates a conjunction with its De Morgan form and separates it from its swapped form" $ do
    let conjunction = And (Input 0) (Input 1)
    agree conjunction (Not (Or (Not (Input 0)) (Not (Input 1)))) @?= True
    agree conjunction (And (Input 1) (Input 0)) @?= False
    map (\after -> certifies 1 [ProofInput 1 "&01" after]) ["!|!0!1", "&10"] @?= [True, False]

{- | The checker of proof inputs, which parses the notation and asks the extracted kernel, against the reference evaluator.
A term of more than 64 characters is outside the notation, so the checker certifies no pair that holds one.
Both shapes of a proof input for one occurrence give the same answer.
-}
kernelDecision :: Property
kernelDecision = withTests 400 . property $ do
    (left, right) <- forAll (genPair 4)
    let expected = all ((<= 64) . length . notation) [left, right] && agree left right
        before = Text.pack (notation left)
        after = Text.pack (notation right)
    cover 15 "terms that the reference evaluator equates" expected
    cover 15 "terms that the reference evaluator separates" (not expected)
    cover 1 "a term outside the notation" (any ((> 64) . length . notation) [left, right])
    certifies 1 [ProofInput 1 before after] === expected
    certifies 1 [LocatedProof [1] before after] === expected

{- | The checker on the scalar notation and the reference evaluator, which gives each slot the values 0 and 1 and a failure.
Two linear terms with the same results there have the same form and the same order of first demands.
-}
scalarDecision :: Property
scalarDecision = withTests 400 . property $ do
    (left, right) <- forAll (genNumberPair 3)
    let terms = map scalarNotation [left, right]
        expected = all ((<= 64) . tokens) terms && agreeOn [0, 1] [0 .. 2] (`quantity` left) (`quantity` right)
    cover 15 "numbers that the reference evaluator equates" expected
    cover 15 "numbers that the reference evaluator separates" (not expected)
    certifies 1 [LocatedProof [1] (Text.pack before) (Text.pack after) | [before, after] <- [terms]] === expected

jointTest :: TestTree
jointTest = testCase "specializes two switches with one identity simultaneously" $ do
    key <- either (fail . show) pure (parseMutantId "0123456789abcdef")
    let lit :: Bool -> LHsExpr GhcTc
        lit value = located (XExpr (ConLikeTc (RealDataCon (if value then trueDataCon else falseDataCon)) [] []))
        branch :: LHsExpr GhcTc -> LHsExpr GhcTc -> LHsExpr GhcTc -> LHsExpr GhcTc
        branch p yes no = located (HsIf noExtField p yes no)
        switched :: Int -> LHsExpr GhcTc
        switched index = branch predicate (lit True) (lit False)
          where
            predicate :: LHsExpr GhcTc
            predicate = located (HsVar noExtField (L (noAnnSrcSpan (mkGeneralSrcSpan (fsLit ("infector switch " <> show index)))) trueDataConId))
        original = branch (lit False) (lit False) (lit False)
    region <- maybe (fail "unsupported original") pure (booleanRegion original)
    let inputs :: LHsExpr GhcTc -> [ProofInput]
        inputs = map snd . regionInputs (Map.singleton (varName trueDataConId) key) region
    certifies 1 (inputs (branch (switched 1) (lit False) (lit False))) @?= True
    certifies 1 (inputs (branch (lit False) (switched 1) (lit False))) @?= True
    certifies 2 (inputs (branch (switched 1) (switched 2) (lit False))) @?= False
  where
    located :: (HasAnnotation l) => a -> GenLocated l a
    located = L (noAnnSrcSpan generatedSrcSpan)

directTests :: [TestTree]
directTests =
    [ testCase "observes direct source edits under the compiler that built the suite at -O0" (directEdits "-O0")
    , testCase "observes direct source edits under the compiler that built the suite at -O1" (directEdits "-O1")
    ]

{- | Builds the fixture's program, the same program after every source edit, and the same program with one negated comparison, all without the plugin.
The probes of the three programs run at the same time, so the probes that loop take one deadline together.
-}
directEdits :: String -> Assertion
directEdits level = withWorkspace $ \workspace -> do
    source <- TextIO.readFile ("fixtures" </> "switch" </> "boolean-proof" </> "Main.hs")
    let edited = Text.replace "a < b" "a <= b" . Text.replace "a + a < b" "a + a <= b" . Text.replace "a + 1 < a" "a < a - 1" . Text.replace "not (a > 0)" "a <= 0" . Text.replace "x < 1" "x <= 1" . Text.replace "code > 0x10FFFF" "code <= 0x10FFFF" . Text.replace "p && p" "p || p" . Text.replace "False && (p" "False || (p" . Text.replace "p && q" "q && p" . Text.replace "n + 0" "n - 0" . Text.replace "n + n < 1" "n + n <= 1" . Text.replace "n + 1 else n" "n - 1 else n"
        probes :: [[String]]
        probes = [["repeat", value] | value <- ["true", "false", "io", "error", "loop"]] <> [["mask", "io"], ["mask", "loop"], ["io", "error"]] <> [["offset", value] | value <- ["huge", "io", "error", "loop"]] <> [["boundary", value] | value <- ["huge", "negative", "zero"]] <> [["hidden", value] | value <- ["true", "false", "io", "loop"]]
        guardedProbes :: [[String]]
        guardedProbes = [["guard-min"], ["guard-order"], ["case-word"], ["case-equal"], ["character"], ["equal-char"], ["parity", "huge", "negative"], ["parity", "negative", "huge"], ["parity", "io", "zero"], ["parity", "zero", "error"], ["parity", "io", "error"], ["parity", "error", "io"], ["parity", "loop", "zero"], ["wrap"], ["nan"], ["shadow"], ["escape"]]
        inputs = probes <> guardedProbes
        build :: String -> Text.Text -> IO FilePath
        build label program = do
            let root = workspaceRoot workspace
                exe = root </> label
                path = root </> "Main.hs"
            TextIO.writeFile path program
            compiler <- compilerProcess ["-v0", level, "-fforce-recomp", "-outputdir", root, "-o", exe, path]
            exe <$ readCreateProcess compiler ""
        printed :: Observation -> IO (Maybe String)
        printed observation = case observation of
            PassedDeadline -> pure Nothing
            Finished code out err -> assertEqual (Char8.unpack err) ExitSuccess code >> pure (Just (Char8.unpack out))
        io, call :: Maybe String
        io = Just "IO user error (first payload)\n"
        call = Just "ErrorCall second payload\n"
        shared = [Just "True\n", Just "False\n", io, call, Nothing]
        integerAndBranch = [Just "True\n", io, call, Nothing, Just "False\n", Just "True\n", Just "True\n", Just "True\n", Just "True\n", io, Nothing]
        yes, no :: Maybe String
        yes = Just "True\n"
        no = Just "False\n"
        guarded = [no, yes, yes, no, yes, no, no, yes, io, call, io, call, Nothing]
    before <- build "original" source
    after <- build "edited" (edited source)
    negated <- build "negated" (Text.replace "code > 0x10FFFF" "not (code > 0x10FFFF)" source)
    observations <- observeRuns probeDeadline ([(exe, input) | exe <- [before, after], input <- inputs] <> [(negated, ["escape"])]) []
    (ofBefore, (ofAfter, ofNegated)) <- fmap (splitAt (length inputs)) . splitAt (length inputs) <$> traverse printed observations
    ofBefore @?= shared <> [no, no, io] <> integerAndBranch <> guarded <> [yes, yes, no, no]
    ofAfter @?= shared <> [io, Nothing, call] <> integerAndBranch <> guarded <> [no, no, yes, yes]
    ofNegated @?= [yes]
