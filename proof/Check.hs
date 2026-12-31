-- | Recheck the theorems and reproduce the Haskell module shipped by both packages.
module Main (main) where

import Control.Monad (unless, when)
import Data.Char (isAlphaNum)
import Data.List (dropWhileEnd, isPrefixOf, tails)
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))
import System.Process (readProcess)

main :: IO ()
main = do
    arguments <- getArgs
    root <- getCurrentDirectory
    let units = ["ReachableDecisions", "BooleanEquivalence", "BranchEquivalence", "IntegerEquivalence", "GuardPaths", "GroupDuplicates", "Examples", "Extract"]
        sources = map (<> ".v") units
        productFile = "infector/plugin/protocol/Infector/Protocol/BooleanKernel.hs"
        proofImage = "rocq/rocq-prover:9.1.1@sha256:9a1e969649a3cc3c6f310d5be5a842e2187384560337c6c0807aba9f8565efba"
    printed <- concat <$> mapM (checkSource . (root </>) . ("proof" </>)) sources
    unless (printed == audited) (die ("The sources print the assumptions of other theorems than the audited ones: " <> unwords printed))
    output <-
        readProcess
            "docker"
            [ "run"
            , "--rm"
            , "--platform"
            , "linux/amd64"
            , "--network"
            , "none"
            , "--cpus"
            , "2"
            , "--memory"
            , "2g"
            , "--volume"
            , (root </> "proof") <> ":/sources:ro"
            , "--workdir"
            , "/tmp"
            , proofImage
            , "sh"
            , "-ec"
            , unlines $
                ["cp /sources/*.v ."]
                    <> map ("rocq compile " <>) sources
                    <> ["rocq check -silent -o " <> unwords units <> " 2>&1", "cat BooleanKernel.hs"]
            ]
            ""
    let (audit, generated) = break ("module BooleanKernel where" `isPrefixOf`) (lines output)
        (theorems, context) = span (== "Closed under the global context") audit
    unless (length theorems == length audited && "* Axioms: <none>" `elem` context) (die ("Unexpected proof assumptions: " <> unlines audit))
    body <- case generated of
        _ : rest -> pure (unlines (map document (dropWhileEnd null rest)))
        [] -> die "Rocq did not produce the Haskell module."
    source <- readProcess "fourmolu" ["--no-cabal", "--ghc-opt=-XGHC2021", "--config", "fourmolu.yaml", "--stdin-input-file", productFile] (moduleHeader <> body)
    case arguments of
        ["--write"] -> writeFile productFile source
        [] -> do
            shipped <- readFile productFile
            unless (shipped == source) (die "The shipped Boolean checker differs from Rocq extraction.")
        _ -> die "Usage: mise run proof [--write]"

-- | Give the exposed declarations Haddock text without editing the extracted definitions.
document :: String -> String
document line = case words line of
    "data" : name : _ -> describe name
    name : "::" : _ -> describe name
    _ -> line
  where
    describe name = case lookup name documentation of
        Just description -> "-- | " <> description <> "\n" <> line
        Nothing -> line

-- | Descriptions of the types and functions in the export list.
documentation :: [(String, String)]
documentation =
    [ ("Positive", "A positive integer in binary with the low bit on the outside.")
    , ("Z", "A signed integer with a separate constructor for zero.")
    , ("Slot", "One of the eight input positions shared by the two expressions.")
    , ("Expr", "A Boolean expression with ordered tests and conditional branches.")
    , ("equivalent", "Check whether two bounded Boolean expressions agree on the result and input demands.")
    , ("Plan", "A selection of certified mutants and any mutants that still need measurements.")
    , ("schedule", "Partition the selection and request baselines when a mutant needs measurement.")
    , ("exact_positions", "Check for a positive count and the complete sequence of positions from one to the count.")
    , ("Choice", "A tree of Boolean tests whose leaves identify opaque results.")
    , ("equivalent_branches", "Check whether two bounded trees select the same leaf and demand the same inputs.")
    , ("Number", "An integer expression with one argument, constants, addition, and subtraction.")
    , ("Boundary", "A strict or inclusive lower or upper comparison.")
    , ("Calculation", "An integer quantity or a comparison of two quantities.")
    , ("integer_equivalent", "Check whether two quantities or two comparisons agree for every integer argument.")
    , ("Scalar", "An integer expression over input slots and constants with addition and subtraction.")
    , ("Relation_kind", "One of six comparisons of two scalar expressions.")
    , ("Predicate", "A guard with comparisons, negation, and short-circuit connectives.")
    , ("Path", "A tree of guards whose leaves identify destinations.")
    , ("guarded_equivalent", "Check whether two guarded paths agree on the destination and input demands.")
    , ("scalar_equivalent", "Check that the normal forms and the order of first demands agree.")
    , ("representative", "Return the first related candidate only if its coverage matches and its result is conclusive.")
    ]

-- | The package namespace and public names around the declarations generated by Rocq.
moduleHeader :: String
moduleHeader =
    unlines
        [ "{-# OPTIONS_GHC -Wno-missing-kind-signatures -Wno-missing-role-annotations #-}"
        , "{- HLINT ignore \"Avoid lambda\" -}"
        , "{- HLINT ignore \"Eta reduce\" -}"
        , "{- HLINT ignore \"Redundant bracket\" -}"
        , "{- HLINT ignore \"Use camelCase\" -}"
        , "{- HLINT ignore \"Use const\" -}"
        , "{- HLINT ignore \"Use lambda-case\" -}"
        , "{- HLINT ignore \"Use record patterns\" -}"
        , ""
        , "-- | Rocq generates the equivalence checkers and campaign scheduler."
        , "module Infector.Protocol.BooleanKernel (Slot (..), Expr (..), Choice (..), Positive (..), Z (..), Number (..), Boundary (..), Calculation (..), Plan (..), Scalar (..), Relation_kind (..), Predicate (..), Path (..), equivalent, equivalent_branches, integer_equivalent, guarded_equivalent, scalar_equivalent, schedule, representative, exact_positions) where"
        ]

{- | The theorems that the shipped kernel rests on, in the order in which the sources print their assumptions.
Rocq prints one closed context for each of them, so the sources must name exactly these theorems for the count of closed contexts to cover them.
-}
audited :: [String]
audited =
    [ "compare_paths_spec"
    , "boolean_search_decision"
    , "equivalent_sound"
    , "classified_selection"
    , "classified_once"
    , "no_measurements_skip_suites"
    , "exact_positions_spec"
    , "each_position_once"
    , "branch_search_decision"
    , "equivalent_branches_sound"
    , "integer_equivalent_sound"
    , "skip_suites_iff_all_proven"
    , "equivalent_branch_results"
    , "guarded_equivalent_sound"
    , "guarded_search_decision"
    , "opposite_machine_offset"
    , "guarded_programs_agree"
    , "scalar_programs_agree"
    , "normal_correct"
    , "scalar_equivalent_sound"
    , "representative_measured"
    , "representative_first"
    , "unproven_measured"
    , "unique_destination"
    ]

-- | Refuses a source with an unfinished proof or an unchecked assumption, and gives the theorems whose assumptions the source prints.
checkSource :: FilePath -> IO [String]
checkSource path = do
    source <- readFile path
    let tokens = words [if isAlphaNum c || c == '_' then c else ' ' | c <- source]
        forbidden = ["Admitted", "admit", "Abort", "Axiom", "Axioms", "Conjecture", "Parameter", "Parameters", "bypass_check"]
    when (any (`elem` forbidden) tokens) (die ("Unfinished proof or unchecked assumption in " <> path))
    pure [name | "Print" : "Assumptions" : name : _ <- tails tokens]
