---
status: proposed
date: 2026-12-12
---

# Reuse journaled runs while their inputs match

## Context

A campaign kept every status in memory, so an interruption lost them.
On containers, an interruption after 60 minutes lost 1,184 measured mutants.
No handler covers `SIGKILL`, so durability can't wait for the end.

## Decision

Each completed run goes to a JSON Lines journal under `dist-infector`, synced before the next run.
A record names its mutant, suite executable digest, shared inputs, and time or deadline.
A later campaign reuses each record whose inputs match and whose time fits its deadline, and drops records only after measuring.
The selection is no input, so a replay or `--since` keeps the journal, and `--fresh` discards it.

## Alternatives

An interruption handler's report loses everything on `SIGKILL`.
One key for the whole campaign, selection included, discards every run after a replay or one changed test.

## Consequences

Reuse trusts that a suite's outcome follows from the recorded inputs.
A suite that depends on run-time files or inherited variables needs `--fresh` after they change.
Another package selection reuses nothing.
A power loss can lose the newest records.

## Confirmation

A campaign killed between runs resumes with equal statuses.
Reconsider when users report stale reused results.
