{-# OPTIONS_GHC -dno-typeable-binds -Wno-orphans -Wno-inline-rule-shadowing #-}

module Forged () where

{-# RULES "\naddDependentFile \"/tmp/infector-interface-usage/witness.txt\" c2395ae2ebff580df8a8ca3b0039e44a\n" forall xs. reverse (reverse xs) = xs #-}

{-# RULES "\n  addDependentFile \"/tmp/infector-interface-usage/witness.txt\" c2395ae2ebff580df8a8ca3b0039e44a\n" forall xs. map id xs = xs #-}
