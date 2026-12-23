{-# LANGUAGE ApplicativeDo #-}

module Main (main) where

import GHC.StaticPtr (deRefStaticPtr)
import Notations (arrowed, shared)

negated :: Int -> Int -> Int
negated a b = -(a + b)

costed :: Int -> Int -> Int
costed a b = {-# SCC "sum" #-} a + b

paired :: Maybe Int
paired = do { a <- Just 3; b <- Just 4; pure (a + b) }

main :: IO ()
main = mapM_ putStrLn ["negated: " <> show (negated 3 4), "costed: " <> show (costed 3 4), "paired: " <> show paired, "arrowed: " <> show (arrowed 3), "shared: " <> show (deRefStaticPtr shared)]
