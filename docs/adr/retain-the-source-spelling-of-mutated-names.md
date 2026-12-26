---
status: accepted
date: 2026-12-04
---

# Preserve the source spelling of mutated names

## Context

The [graph indegree calculation](https://github.com/haskell/containers/blob/953428ad079d5708df696442f9bdeaccd1acfc6c/containers/src/Data/Graph.hs#L445-L451) passes `(+)` to an accumulator.
GHC reports the parentheses in the occurrence span and resolves the name to the method of `Num`.
The resolved name identifies the defining module even when the source imports it under a different name.

## Decision

Recover the variable token inside the occurrence with [GHC's lexer](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/Parser/Lexer.x).
Verify its spelling, preserve surrounding source text, and resolve the replacement through the written qualifier.
Use the whole edited occurrence for the patch and mutant ID.

## Alternatives

Trimming delimiters leaves both the operator and any copies in comments.
Patching just the variable token discards the occurrence span used by reports and replays.

## Consequences

An import that exposes only the original operator yields a scope rejection.
A local binding can shadow an unqualified replacement.

## Confirmation

Compile the reported edits and compare their output with active switches at both optimization levels.
Reconsider token recovery if GHC exposes source token locations on typechecked identifiers.
