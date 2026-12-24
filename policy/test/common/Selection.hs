-- | The entry point of a suite that fails a run whose pattern selects no test, which tasty's own reporter passes as a run of 0 tests.
module Selection (runSelectedTests, selectionIngredients, refuseEmptySelection, refusesOwnEmptySelection) where

import Data.Foldable (traverse_)
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (ExitFailure))
import System.IO (hPutStrLn, stderr)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, defaultIngredients, defaultMainWithIngredients)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Test.Tasty.Ingredients (Ingredient (TestManager))
import Test.Tasty.Options (lookupOption, setOption)
import Test.Tasty.Patterns.Printer (printAwkExpr)
import Test.Tasty.Patterns.Types (Expr (Or))
import Test.Tasty.Runners (TestPattern (TestPattern), testsNames)

-- | Runs the tests that the command line selects, as tasty's own entry point does, and fails when it selects none.
runSelectedTests :: TestTree -> IO ()
runSelectedTests = defaultMainWithIngredients selectionIngredients

-- | The refusal of an empty selection, and then tasty's own ingredients.
selectionIngredients :: [Ingredient]
selectionIngredients = refuseEmptySelection : defaultIngredients

{- | Takes the run when an alternative of its pattern matches no test and fails it, and leaves every other run to the next ingredient.
A task that selects tests by their names would otherwise pass after a change to one of those names.
The alternatives are the operands of @||@ at the top of the pattern, so a task that names two tests fails when either name is gone.
-}
refuseEmptySelection :: Ingredient
refuseEmptySelection = TestManager [] $ \options tree ->
    let TestPattern chosen = lookupOption options
        matchesNone alternative = null (testsNames (setOption (TestPattern alternative) options) tree)
     in case filter matchesNone (maybe [Nothing] (map Just . alternatives) chosen) of
            [] -> Nothing
            unmatched -> Just (False <$ traverse_ (hPutStrLn stderr . refusal) unmatched)
  where
    alternatives :: Expr -> [Expr]
    alternatives (Or left right) = alternatives left <> alternatives right
    alternatives expression = [expression]

    refusal :: Maybe Expr -> String
    refusal = maybe "The suite holds no test." (\expression -> "The pattern " <> printAwkExpr expression <> " matches no test.")

{- | Starts the suite's own executable with a pattern that no test matches, and expects status 1 and the line that names the pattern.
An entry point lists this test among its own, so that a return to tasty's own entry point fails the suite.
-}
refusesOwnEmptySelection :: TestTree
refusesOwnEmptySelection =
    testCase "ends its own run with status 1 when the pattern selects no test" $ do
        executable <- getExecutablePath
        (status, _, errors) <- readProcessWithExitCode executable ["--pattern", unmatched] ""
        assertEqual ("the status of a run with this standard error:\n" <> errors) (ExitFailure 1) status
        assertBool ("standard error names no unmatched pattern:\n" <> errors) (("The pattern " <> unmatched <> " matches no test.") `elem` lines errors)
  where
    unmatched :: String
    unmatched = "/a name that no test of the suite carries/"
