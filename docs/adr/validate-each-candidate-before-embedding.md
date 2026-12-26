---
status: accepted
date: 2026-11-30
---

# Validate each candidate before embedding

## Context

A replacement that looks well typed can still produce ill-typed Core, for example through class dictionaries.
No candidate may break the user's build.

## Decision

The plugin desugars the original and each replacement alone, Lints them in order until one fails, with free variables in scope, and requires `eqType` on their Core types.
Failing desugaring, Lint, or type comparison gives `desugar-diagnostic`, `core-lint`, or `type-mismatch`.
A displaced occurrence gets its own rejection.
By the position rule, in-place occurrences of one mutant id come from one written occurrence and share one guard.
In the GHC 9.14.1 source, `hsWrapperType` alone ignores dictionary arguments.

## Alternatives

Comparing source types is cheaper but misses dictionary mismatches.
Compiling each mutant alone catches every error but costs one build per mutant.

## Consequences

Each candidate costs two desugarings and up to two Lint passes.

## Confirmation

In experiment 2, only Lint rejected the `/` and `<` replacements of `+` and `==`, only `eqType` rejected `negate`, and `-` passed.
An unvalidated ill-typed rewrite failed only under `-dcore-lint`, also in experiment 5 and the compile suite's canary.
Validating 10,000 candidates took under 40 ms.
Test catalogs pin `type-mismatch` and `core-lint`.
Reconsider if validation breaks the compile-time budget.
