---
status: proposed
date: 2026-12-12
---

# Reuse journaled runs while their inputs match

## Context

A campaign kept every status in memory until its end, so an interruption lost them.
On containers, an interruption after 60 minutes lost 1,184 measured mutants.
No handler covers `SIGKILL`, so durability can't wait for the end.

## Decision

The campaign appends each completed run to a JSON Lines journal under `dist-infector` and syncs it before the next run.
Each record names its mutant, its suite's executable digest, and the campaign's shared inputs.
A later campaign runs the baselines, reuses each record whose inputs match, and measures the rest.
The selection is no input, so a replay or `--since` keeps the journal.
`--fresh` discards it.

## Alternatives

An interruption handler's report loses everything on `SIGKILL`.
One key for the whole campaign, selection included, discards every run after a replay or one changed test.

## Consequences

Reuse trusts that a suite's outcome follows from the recorded inputs.
A suite that reads other files or inherited variables needs `--fresh`.
Another package selection changes the build and reuses nothing.

## Confirmation

A campaign killed between runs resumes with equal statuses.
Reconsider when users report stale reused results.
