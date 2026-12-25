---
status: proposed
date: 2026-12-26
---

# Cap the captured output of a run at 64 mebibytes

## Context

A suite writes its two output files itself, so a mutant that prints without end fills the disk until its deadline.
No design fixed the cap that `output limit` names.
This record extends [classify unverifiable runs as inconclusive](classify-unverifiable-runs-as-inconclusive.md).

## Decision

`outputLimitBytes` of `Infector.Core.SuiteRun` caps both files of one run together at 67,108,864 bytes.
The deadline's poll reads both sizes, ends the group of a run beyond the cap with `SIGKILL`, and answers `ExceededOutputLimit`.
A run past its deadline at the same poll ends as `TimedOut`.

## Alternatives

A few mebibytes would turn a kill with a long failure report into `output limit`.
A gibibyte lets eight parallel runs hold eight gibibytes.
An option would add the cap to the journal's inputs.
No cap keeps the unbounded write.

## Consequences

A run passes the cap by what it writes between two polls, up to ten milliseconds apart.
The contract's largest legitimate run writes two mebibytes, 1/32 of the cap.

## Confirmation

A contract case ends a stand-in and its children one byte beyond the cap.
Reconsider when a suite's legitimate output reaches a tenth of the cap.
