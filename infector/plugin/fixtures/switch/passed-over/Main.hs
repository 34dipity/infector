{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE ViewPatterns #-}

module Main (main) where

summed :: Int -> Int
summed a = case (# a + 1 | #) :: (# Int | Bool #) of
    (# n | #) -> n
    (# | _ #) -> 0

implicit :: Int -> Int
implicit a = let ?step = a + 1 in ?step

recursive :: Int -> Maybe Int
recursive a = do
    rec let b = a + 2
        c <- Just (b + 1)
    Just c

knotted :: Int -> Maybe Int
knotted a = mdo
    c <- Just (b + 1)
    let b = a + 2
    Just c

newtype Box = Box {held :: Int}

selected :: Int -> Int
selected a = (Box (a + 1)).held

viewed :: Int -> Int -> Int
viewed a (max (a + 1) -> b) = b

main :: IO ()
main =
    mapM_
        putStrLn
        [ "unboxed sum: " <> show (summed 1)
        , "implicit parameter: " <> show (implicit 1)
        , "rec statement: " <> show (recursive 1)
        , "mdo block: " <> show (knotted 1)
        , "field selection: " <> show (selected 1)
        , "view pattern: " <> show (viewed 1 0)
        ]
