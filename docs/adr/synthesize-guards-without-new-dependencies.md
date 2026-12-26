---
status: accepted
date: 2026-11-30
---

# Synthesize guards without new dependencies

## Context

Guards read the environment and write trace files.
The decisive constraint is that the user's packages gain no dependency and no `.cabal` edit.

## Decision

Each guard is a top-level `Bool` binding that GHC never inlines and evaluates at most once.
Its right-hand side refers only to `ghc-internal` entities like `lookupEnv`, `unsafePerformIO`, and `writeFile`.
In GHC 9.14.1, `ghc-pkg field base depends` lists `ghc-internal`, so no package gains a dependency.
The module `Infector.Ghc.Switch` owns the synthesis.

## Alternatives

A runtime package gives guards source code but needs a `build-depends` entry in every instrumented package.
A per-module C stub avoids that entry but adds foreign calls and a C toolchain.
Both stay fallbacks behind the same module.

## Consequences

The plugin builds Core by hand from `ghc-internal` names that can move between releases.

## Confirmation

In experiment 2, `VarBind` guards passed `-dcore-lint`, `-dstg-lint`, and `-dcmm-lint` at `-O0` and `-O1`, also with exposed unfoldings, were never copied into importers, linked, and ran.
A module built with `-hide-all-packages -package base` depended only on `base`.
Compile-suite sessions pass the three Lints at both levels, link, and run with only `base` exposed.
Reconsider with a fallback if a step fails.
