{-# LANGUAGE TemplateHaskell #-}

module Generators (choice, chooser, chosen, flag, typedChosen, typedFlag) where

import Language.Haskell.TH (Code, Dec, Exp, Q)
import Language.Haskell.TH.Quote (QuasiQuoter (QuasiQuoter, quoteDec, quoteExp, quotePat, quoteType))

chosen :: Q Exp
chosen = [|\p n -> if p then n + 1 else n :: Int|]

choice :: QuasiQuoter
choice =
    QuasiQuoter
        { quoteExp = const chosen
        , quotePat = const (fail "choice quotes an expression alone")
        , quoteType = const (fail "choice quotes an expression alone")
        , quoteDec = const (fail "choice quotes an expression alone")
        }

chooser :: Q [Dec]
chooser =
    [d|
        declared :: Bool -> Int -> Int
        declared p n = if p then n + 1 else n
        |]

flag :: Q Exp
flag = [|True|]

typedChosen :: Code Q Int
typedChosen = [||if read "True" then 2 else 1||]

typedFlag :: Code Q Bool
typedFlag = [||True||]
