---
status: accepted
date: 2026-12-04
---

# Switch instantiated functions at the written name

## Context

In `P.sum @[] @Integer`, the source edit changes `P.sum`, while the switch must supply the `Foldable` and `Num` dictionaries.
GHC retains each [visible type argument](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/type_applications.html) between the function and its evidence wrappers.

## Decision

Use the written name's span for the patch, mutant ID, and match with renamed source.
Validate and switch the instantiated function with its type arguments and evidence in their original order.
GHC's [desugarer](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/HsToCore/Expr.hs#L665-L675) applies the checked type argument directly to the function.

## Alternatives

Switching the bare identifier leaves its explicit instantiation outside validation.
Editing the entire expression would put the written type arguments into the patch and its ID.

## Consequences

The source span and the expression used for Core validation can have different extents.
Each term operand still occurs once.

## Confirmation

Compare the active switch with the compiled edit for a qualified fold with two type arguments and an operator used with parentheses.
Reconsider the representation if GHC changes how it records explicit instantiation.
