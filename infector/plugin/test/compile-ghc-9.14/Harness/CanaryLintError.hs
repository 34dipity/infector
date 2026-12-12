-- | The text of Core Lint's error about the canary's rewrite, as GHC 9.14 words it.
module Harness.CanaryLintError (canaryLintErrorFragments) where

-- | Texts that the error holds: the signature of @/@, and the @Num@ dictionary where @/@ expects a @Fractional@ one.
canaryLintErrorFragments :: [String]
canaryLintErrorFragments = ["Application error in expression", "Function type = forall a. Fractional a => a -> a -> a", "exp_arg_ty: Fractional", "arg: $dNum"]
