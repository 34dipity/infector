{-# LANGUAGE Arrows #-}
{-# LANGUAGE StaticPointers #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Notations (arrowed, quoted, shared) where

import Control.Arrow (returnA)
import GHC.StaticPtr (StaticPtr)
import Language.Haskell.TH (Exp, Q)

arrowed :: Int -> Int
arrowed = proc n -> returnA -< n + 1

quoted :: Q Exp
quoted = [|1 + 2 :: Int|]

shared :: StaticPtr Int
shared = static (3 + 4)
