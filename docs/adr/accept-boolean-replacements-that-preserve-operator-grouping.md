---
status: accepted
date: 2026-12-04
---

# Accept Boolean replacements that preserve operator grouping

## Context

Changing the conjunction in a size comparison preserves grouping.
Replacing one connective in a chain can move an operand or introduce ambiguity.

## Decision

Compare adjacent operators using the fixities in GHC's renamed tree.
Accept a Boolean replacement when every affected pair still groups on the original side.
Use [GHC's fixity comparison](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/Types/Fixity.hs) to reject conflicts at equal precedence.
Parentheses delimit chains.
Keep the rejection for a section and its adjacent infix operand when the section's fixity is unavailable.

## Alternatives

Rejecting every adjacent operator misses the [set library's proper subset check](https://github.com/haskell/containers/blob/953428ad079d5708df696442f9bdeaccd1acfc6c/containers/src/Data/Set/Internal.hs#L688-L691).
Parenthesizing a larger expression would change the patch span and mutant ID.

## Consequences

Accepted replacements edit one operator and retain its source coordinates.
Regrouping gets the rejection detail `fixity`.

## Confirmation

Compare each accepted switch with the compiled source patch at both optimization levels.
Check refusals for a changed association and for incompatible fixity declarations.
Reconsider wider patches when a user needs a replacement that requires parentheses.
