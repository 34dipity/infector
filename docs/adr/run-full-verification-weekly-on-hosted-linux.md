---
status: proposed
date: 2026-12-23
---

# Run full verification weekly on hosted Linux

## Context

The [local verification decision](run-full-verification-locally.md) reconsiders its split when a defect depends on hosted Linux, and no check observes one.
GHC 9.10 and 9.12 run only through `mise run check:local`.
A cold [hosted run](https://github.com/34dipity/infector/actions/runs/47745673262) spent 65 minutes in `check`, `e2e`, and `test:compatibility`.

## Decision

The workflow `full-verification` runs weekly on `main` and on request for any ref.
One Linux runner runs `check`, `e2e`, and the tasks of `test:compilers` without a cache.
No ruleset requires the job, and a failed scheduled run opens an issue.

## Alternatives

Local suites alone leave a Linux defect to people who install a release.
The job on each pull request holds a runner for hours on every change.
A job for each series ends sooner and installs the tools three times.

## Consequences

A Linux defect surfaces within a week of its merge.
A run holds one standard runner for hours, which GitHub doesn't bill to a public repository.

## Confirmation

Start the workflow once on `main` and time its steps.
Reconsider the schedule when a run nears the six-hour job limit.
