{-# LANGUAGE MonadComprehensions #-}
{-# LANGUAGE ParallelListComp #-}
{-# LANGUAGE TransformListComp #-}
module Monadic (paired, rows, select) where

import Data.Maybe (maybeToList)

select :: Int -> Maybe (Maybe Int) -> Maybe Int
select n source = [x + n | Just x <- source, x < n]

paired :: Maybe Int -> Int -> Maybe (Int, Int)
paired input n = [(x, y) | x <- input | y <- Just (n - 1)]

rows :: Int -> Int -> Maybe a -> [a]
rows n limit input = [x | x <- input, then (if n < limit then const [] else maybeToList)]
