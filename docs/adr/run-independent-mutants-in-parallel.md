---
status: accepted
date: 2026-12-13
---

# Run independent mutants in parallel

## Context

On containers at `953428ad`, one suite took 498 of 668 seconds across three starts.
Its runs need to overlap.

## Decision

`--jobs N` limits simultaneous runs independently of [Cabal's build jobs](https://cabal.readthedocs.io/en/stable/cabal-project-description-file.html#cfg-field-jobs).
Default to one.
Keep suite order per mutant and wait for eligible representatives.
[Journal completed runs](reuse-journaled-runs-while-their-inputs-match.md) before reusing a slot.
[Report each decision](report-each-measured-mutant-while-the-campaign-runs.md) as it arrives.
The core fills free slots.
The interpreter manages [guarded commands](stop-command-groups-when-the-campaign-dies.md).

Keep both isolated baselines.
Isolate suites that fail concurrent checks.
[Confirm timeouts in isolation](classify-unverifiable-runs-as-inconclusive.md) before advancing to another suite.

## Alternatives

Without contention, replaying the durations in pairs takes 481 seconds, versus 335 with immediate replacement.
Deferring confirmation saves work if another suite detects the mutant.
Missing observations then cost three runs for two decided mutants on containers.

## Consequences

Concurrent checks can miss interference.
Separate output, trace, and temporary paths.
Confirmation can leave slots idle.

## Confirmation

Vary completion order and interrupt overlapping runs.
Replay a timeout followed by detection without remeasurement.
Reconsider if parallel runs change verdicts or slow campaigns.
