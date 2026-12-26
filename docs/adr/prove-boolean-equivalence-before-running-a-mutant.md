---
status: accepted
date: 2026-12-06
---

# Prove Boolean equivalence before running a mutant

## Context

Swapping the outer connective in `False && (p && False)` preserves the truth table but can force `p`.
[Haskell 2010 specifies short-circuit evaluation](https://www.haskell.org/onlinereport/haskell2010/haskellch9.html).

## Decision

Compare results and first demands under every Boolean assignment.
Rocq checks preservation of values, synchronous exception identities and payloads, and divergence.
[Rocq generates the Haskell checker and scheduler](https://rocq-prover.org/doc/V9.1.1/refman/addendum/extraction.html).

GHC identities distinguish standard operations and shared variables.
The adapter specializes each ID's switches together and checks their occurrence count.
Every compiling unit's manifest must match the source, bundled build, and interface fingerprint.
The extracted plan partitions selected IDs.
It requests two baseline rounds when measurement is necessary and zero launches otherwise.

## Alternatives

Measuring every mutant costs launches even for identical behavior.
Truth tables miss changes in demand.

## Consequences

The model assumes pure sequential evaluation, stable inputs, and faithful translation from typed GHC syntax.
Custom rules, instrumentation, missing proofs, and terms exceeding 64 nodes or eight variables require measurement.

## Confirmation

Compare direct edits at `-O0` and `-O1` and count suite launches.
Revisit the boundary when a compiler form changes observable demand.
