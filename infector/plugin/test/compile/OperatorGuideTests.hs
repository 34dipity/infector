{-# LANGUAGE OverloadedStrings #-}

-- | The operator section of the user guide against the catalog that the product's plugin takes.
module OperatorGuideTests (operatorGuideTests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Ghc.Catalog (Catalog (catalogOperator), productCatalog)
import Infector.Protocol.OperatorCatalog (OperatorSwap (swapExample, swapOriginal, swapReplacement), familyName, familySwaps)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)
import UserGuide (assertGuideBlocks)

operatorGuideTests :: TestTree
operatorGuideTests =
    testGroup
        "user guide"
        [ testCase "lists exactly the operator ids of the product catalog and each swap of the nine families as the catalog gives it" $
            assertGuideBlocks "## Look up an operator" [operatorIds, familyRows]
        ]

-- | The id of each operator of the product's catalog on a line of its own, in the catalog's order.
operatorIds :: Text
operatorIds = Text.unlines (map catalogOperator (productCatalog []))

{- | One row for each swap of each family: the family's id, the original name, the replacement, and the GHCi expression of the swap.
Two spaces separate the columns, and each of the first three columns has the width of its longest cell.
-}
familyRows :: Text
familyRows = Text.unlines (map row swaps)
  where
    swaps :: [(Text, OperatorSwap)]
    swaps = [(familyName family, swap) | family <- [minBound .. maxBound], swap <- familySwaps family]

    row :: (Text, OperatorSwap) -> Text
    row swap = Text.intercalate "  " (map (padded swap) [fst, swapOriginal . snd, swapReplacement . snd] <> [swapExample (snd swap)])

    padded :: (Text, OperatorSwap) -> ((Text, OperatorSwap) -> Text) -> Text
    padded swap cell = Text.justifyLeft (maximum (map (Text.length . cell) swaps)) ' ' (cell swap)
