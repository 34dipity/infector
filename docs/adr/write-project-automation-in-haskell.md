---
status: proposed
date: 2026-11-30
---

# Write project automation in Haskell

## Context

The repository needs gates for formatting, lint, missing signatures, forbidden imports, and `.cabal` layout.
The decisive constraint is automation that the project's existing toolchain type-checks and tests.

## Decision

Project-specific automation is Haskell code built with the pinned GHC.
Each `mise` task stays a thin call into that code or into a pinned tool.

## Alternatives

Shell or Python scripts start faster but add a second language and runtime to every contributor's setup.
A Rust tool adds a second compiler toolchain.

## Consequences

Automation compiles before it runs, which slows the first gate run on a clean machine.

## Confirmation

`repository-gates`, built from `policy/` with the pinned GHC, runs the ten gates and the test suites, and each gate's `mise` task but [`check:ci`](compare-the-runs-of-the-required-task-with-the-gates.md) calls it.
`mise run test` shows every gate but `warnings` deciding its fixtures, except those of suppression, a redundant bracket, and a parse error, which the end-to-end suite runs.
`mise run e2e` runs the end-to-end policy suite, which shows the same for `warnings`.
It also shows that the compiled command accepts an unmodified copy of the repository's gate inputs.
Reconsider if compiling the automation dominates the fast gate.
