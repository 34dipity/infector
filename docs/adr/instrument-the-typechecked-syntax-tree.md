---
status: accepted
date: 2026-11-30
---

# Instrument the typechecked syntax tree

## Context

A mutant must keep the program well typed and must map to exact source text.
The decisive constraint is that one ill-typed candidate never fails the user's module.

## Decision

The plugin rewrites `tcg_binds` in `typeCheckResultAction`, which runs between zonking and desugaring.
GHC's coverage instrumentation rewrites the same typechecked tree after this point, which sets the precedent.

## Alternatives

Rewriting the renamed tree lets mutant branches take part in type inference, so one ill-typed candidate fails the whole module.
A Core plugin works on typed code but loses exact source spans and the identity of source operators.

## Consequences

The traversal depends on a representation that changes between GHC releases, so it lives in the version-specific `ghc-api` library.
It must recognize expanded forms such as infix applications, sections, and `do` blocks, and unexpanded ones such as `NegApp`.

## Confirmation

Experiment 1 on 2026-11-30 dumped the GHC 9.14.1 shapes with `-ddump-tc-ast`.
In experiment 2, a prototype that rewrote `tcg_binds` in this hook passed Core Lint at `-O0` and `-O1` and ran.
Compile-suite fixtures pass Lint that way, and mutants match patched builds.
Reconsider if a supported GHC release stops passing the typechecked tree to plugins.
