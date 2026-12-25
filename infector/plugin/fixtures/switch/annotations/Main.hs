module Main (main) where

{-# ANN module "an annotation of the module" #-}

{-# ANN annotated "an annotation of a binding" #-}
annotated :: Bool -> Char
annotated p = if p then 'a' else 'b'

main :: IO ()
main = putStrLn ("annotated: " <> show (annotated (read "True")))
