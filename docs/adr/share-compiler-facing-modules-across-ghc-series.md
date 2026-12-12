---
status: proposed
date: 2026-12-12
---

# Share compiler-facing modules across GHC series

## Context

[The earlier record](support-one-compiler-release-behind-a-compatibility-library.md) gives each GHC series its own `ghc-api` source directory.
A port to GHC 9.12.4 changed 43 lines in 2 of 11 modules, and the directory took 124 commits in 12 days.
Whole copies would repeat every later change once for each series.

## Decision

A module that every supported series compiles unchanged lives once in a shared directory.
A module that differs has one copy of each distinct text, in a directory named for the series that compile it, and Cabal selects the directories by compiler version.
The test harness follows the same rule.
No source uses conditional compilation.

## Alternatives

Whole directories for each series keep the series independent but multiply each edit.
Conditional compilation keeps one file but spreads version differences through the code.
Pattern synonyms over the syntax tree hide differences but weaken exhaustiveness checks.

## Consequences

A change to a variant module repeats for each distinct text.
A new series can turn a shared module into variants.

## Confirmation

The plugin's suites pass under each series from one tree.
Reconsider when variant modules outnumber shared ones.
