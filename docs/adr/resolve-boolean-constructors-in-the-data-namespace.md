---
status: accepted
date: 2026-12-04
---

# Resolve Boolean constructors in the data constructor namespace

## Context

Parsec uses `False` in a record update to configure reserved word matching.
The constructors `False` and `True` define `Bool` in the [Haskell 2010 Report](https://www.haskell.org/onlinereport/haskell2010/haskellch6.html).

## Decision

Identify a Boolean expression by its resolved data constructor.
Resolve the replacement in the data constructor namespace through the qualifier written at the use.
Apply the existing type and Core Lint checks to the replacement.

## Alternatives

Matching uppercase tokens alone would also select patterns and constructors of other types.
Rewriting Core would lose the spelling needed to check whether a source patch compiles.

## Consequences

The GHC adapter must distinguish constructor occurrences from variable occurrences.
An import exposing only one Boolean constructor can yield a scope rejection.

## Confirmation

Compare active mutants with compiled source patches for both constructors, qualified imports, and record fields.
Revisit the decision if a supported GHC version changes the representation of constructor occurrences.
