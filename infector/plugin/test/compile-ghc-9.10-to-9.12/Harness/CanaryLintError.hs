-- | The text of Core Lint's error about the canary's rewrite, as GHC 9.10 and 9.12 word it.
module Harness.CanaryLintError (canaryLintErrorFragments) where

-- | Texts that the error holds: the @Fractional@ dictionary that @/@ expects at @Int@, and the @Num@ dictionary that it gets.
canaryLintErrorFragments :: [String]
canaryLintErrorFragments = ["Argument value doesn't match argument type", "Expected arg type: Fractional Int", "Actual arg type: Num Int", "Arg: $dNum"]
