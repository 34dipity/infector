-- | The ingredient that fails a run whose pattern selects no test, which tasty's own reporter passes as a run of 0 tests.
module Selection (refuseEmptySelection) where

import System.IO (hPutStrLn, stderr)
import Test.Tasty.Ingredients (Ingredient (TestManager))
import Test.Tasty.Runners (testsNames)

{- | Takes the run when its pattern matches no test and fails it, and leaves every other run to the next ingredient.
A task that selects one test by its name would otherwise pass after a change to that name.
-}
refuseEmptySelection :: Ingredient
refuseEmptySelection = TestManager [] $ \options tree ->
    if null (testsNames options tree)
        then Just (False <$ hPutStrLn stderr "The pattern matches no test.")
        else Nothing
