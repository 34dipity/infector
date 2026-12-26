---
status: accepted
date: 2026-12-06
---

# Negate conditions at the function head

## Context

A condition may itself contain mutable expressions or demand an otherwise unused branch.
Its reported source edit must call the same Boolean function that the plugin embeds.

## Decision

At a written condition of type `Bool`, apply the selected function to the condition once.
The active guard selects Prelude's `not`, and the inactive guard selects identity specialized to `Bool`.
Use the module's name environment to resolve the unqualified spelling or an imported qualifier before reporting the edit.
Preserve the pattern match checker's unconditional alternatives.
Keep layout-sensitive bindings inside and after a condition in their original columns.

## Alternatives

Switching between two copies of a condition duplicates nested instrumentation.
A fixed spelling of `not` can resolve to a local binding or fail to compile.

## Consequences

A condition without a usable spelling or a verifiable pattern match receives a rejection reason.
The compiler-specific traversal must distinguish written conditions from generated expressions.

## Confirmation

At `-O0` and `-O1`, the tests compare inactive and active runs with ordinary builds of the original and edited sources, including a multiline `let`.
Reconsider the scope if a new syntactic form changes the [evaluation rules](https://www.haskell.org/onlinereport/haskell2010/haskellch3.html).
