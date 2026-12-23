-- | The entry point of a suite that fails a run whose pattern selects no test, which tasty's own reporter passes as a run of 0 tests.
module Selection (runSelectedTests, selectionIngredients, refuseEmptySelection) where

import System.IO (hPutStrLn, stderr)
import Test.Tasty (TestTree, defaultIngredients, defaultMainWithIngredients)
import Test.Tasty.Ingredients (Ingredient (TestManager))
import Test.Tasty.Runners (testsNames)

-- | Runs the tests that the command line selects, as tasty's own entry point does, and fails when it selects none.
runSelectedTests :: TestTree -> IO ()
runSelectedTests = defaultMainWithIngredients selectionIngredients

-- | The refusal of an empty selection, and then tasty's own ingredients.
selectionIngredients :: [Ingredient]
selectionIngredients = refuseEmptySelection : defaultIngredients

{- | Takes the run when its pattern matches no test and fails it, and leaves every other run to the next ingredient.
A task that selects one test by its name would otherwise pass after a change to that name.
-}
refuseEmptySelection :: Ingredient
refuseEmptySelection = TestManager [] $ \options tree ->
    if null (testsNames options tree)
        then Just (False <$ hPutStrLn stderr "The pattern matches no test.")
        else Nothing
