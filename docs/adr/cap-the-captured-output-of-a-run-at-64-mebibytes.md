---
status: proposed
date: 2026-12-26
---

# Cap the captured output of a run at 64 mebibytes

## Context

A mutant's endless output fills the disk.
This record extends [classify unverifiable runs as inconclusive](classify-unverifiable-runs-as-inconclusive.md), which names `output limit` without a cap.

## Decision

`outputLimitBytes` of `Infector.Core.SuiteRun` caps a run's two output files together at 67,108,864 bytes.
The deadline's poll reads both sizes and ends a group beyond the cap with `SIGKILL` as `ExceededOutputLimit`.
A run past its deadline at the same poll ends as `TimedOut`.

## Alternatives

A few mebibytes would turn a killed mutant with a long failure report into `output limit`.
A gibibyte lets eight parallel runs hold eight gibibytes.
An optional cap would join the journal's inputs.
No cap keeps the unbounded write.

## Consequences

A run passes the cap between two polls, up to ten milliseconds apart.
It keeps its own ending when it exits before the next poll.
Isolated baselines run without the cap, so a passing suite that writes more has every mutant end as `output limit`.
The contract's largest legitimate run writes 1/32 of the cap.

## Confirmation

A contract case ends a stand-in's group one byte beyond the cap.
Reconsider when legitimate output reaches a tenth of the cap.
