-- | The ingredient that fails a run whose pattern selects no test.
module SelectionTests (selectionTests) where

import Data.Maybe (isNothing)
import Selection (refuseEmptySelection, selectionIngredients)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Ingredients (tryIngredients)
import Test.Tasty.Options (OptionSet, singleOption)
import Test.Tasty.Runners (parseTestPattern)

selectionTests :: TestTree
selectionTests =
    testGroup
        "empty selection"
        [ testCase "fails a run whose pattern matches no test" $ do
            refused <- sequenceA (tryIngredients [refuseEmptySelection] (selecting "/a name that no test carries/") selected)
            refused @?= Just False
        , testCase "leaves a pattern that matches a test, and a run without a pattern, to the next ingredient" $
            [isNothing (tryIngredients [refuseEmptySelection] options selected) | options <- [selecting "/carried/", mempty]]
                @?= [True, True]
        , testCase "fails such a run before tasty's own reporter passes it" $ do
            refused <- sequenceA (tryIngredients selectionIngredients (selecting "/a name that no test carries/") selected)
            refused @?= Just False
        , testCase "fails a run in which one alternative of the pattern matches no test" $ do
            refused <- sequenceA (tryIngredients [refuseEmptySelection] (selecting "/carried/ || /a name that no test carries/") selected)
            refused @?= Just False
        ]
  where
    selected :: TestTree
    selected = testGroup "selected" [testCase "carried" (pure ())]

    selecting :: String -> OptionSet
    selecting = maybe mempty singleOption . parseTestPattern
