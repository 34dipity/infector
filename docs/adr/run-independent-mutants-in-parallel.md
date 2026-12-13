---
status: proposed
date: 2026-12-13
---

# Run independent mutants in parallel

## Context

In three starts on containers at `953428ad`, one suite took 498 of 668 seconds in the journal.
Instances of one suite must be able to overlap.

## Decision

`infector run --jobs N` limits simultaneous suite runs, independently of [Cabal's build jobs](https://cabal.readthedocs.io/en/stable/cabal-project-description-file.html#cfg-field-jobs).
The default is one.
Keep suite order within each mutant and wait for its eligible representatives.
[Journal completed runs](reuse-journaled-runs-while-their-inputs-match.md) before reusing a slot.
[Report each decision](report-each-measured-mutant-while-the-campaign-runs.md) as it arrives.
The core fills free slots.
The interpreter manages [guarded commands](stop-command-groups-when-the-campaign-dies.md).

Keep the two isolated baselines.
Run suites that fail concurrent checks alone.
[Confirm timeouts in isolation](classify-unverifiable-runs-as-inconclusive.md).

## Alternatives

Fixed batches wait for the slowest member.
Replaying the durations with two slots takes 481 seconds in pairs and 335 with immediate replacement, assuming no contention.

## Consequences

Concurrent checks add work and can miss interference.
Runs need separate output, trace, and temporary paths.

## Confirmation

Vary completion order and compare verdicts with serial runs.
Interrupt overlapping runs and verify reuse.
Reconsider if concurrency changes verdicts or slows large campaigns.
