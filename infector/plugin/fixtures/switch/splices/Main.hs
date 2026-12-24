{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Main (main) where

import Generators (choice, chooser, chosen, flag, typedChosen, typedFlag)

spliced :: Bool -> Int -> Int
spliced = $(chosen)

quoted :: Bool -> Int -> Int
quoted = [choice|ignored|]

$(chooser)

typed :: Int
typed = $$(typedChosen)

untypedCondition :: Int -> Int
untypedCondition n = if $(flag) then n else 0

typedCondition :: Int -> Int
typedCondition n = if $$(typedFlag) then n else 0

written :: Bool -> Char
written p = if p then 'a' else 'b'

main :: IO ()
main =
    mapM_
        putStrLn
        [ "splice: " <> show (spliced (read "True") 1)
        , "quasi-quote: " <> show (quoted (read "True") 1)
        , "declaration splice: " <> show (declared (read "True") 1)
        , "typed splice: " <> show typed
        , "untyped condition: " <> show (untypedCondition 7)
        , "typed condition: " <> show (typedCondition 7)
        , "written: " <> show (written (read "True"))
        ]

{-# ANN module "an annotation beside the splices" #-}
