---
status: proposed
date: 2026-12-12
---

# Report an interrupted campaign and end by its signal

## Context

`SIGINT` ended a campaign without a line, and `SIGTERM` and `SIGHUP` left its suite running.
The journal keeps every completed run.

## Decision

infector records the first signal.
Each request waiting for the project lock or a child ends the child's process group and answers as interrupted.
Suites and read-only helpers get `SIGKILL`.
Cabal leads its own session, whose group gets `SIGTERM`, then `SIGKILL` if alive after two seconds.
The core counts undecided mutants as `pending`.
infector ends by the signal's default action, so a shell reports 130, 143, or 129.
An inherited ignored `SIGHUP` or `SIGTERM` stays ignored.

## Alternatives

A main-thread exception loses the core's state and report.
Exiting with 130 hides the signal from shells.
A grace for suites delays every interruption.

## Consequences

`SIGKILL` of infector still leaves the running suite.
A blocked write waits for a second signal, which sends every group `SIGKILL`.
Nothing under cabal can prompt through `/dev/tty`.

## Confirmation

Whole runs send each signal at five points and find no process left.
A cabal ignoring `SIGTERM` ends after the grace or a second signal.
Reconsider when suites need a grace.
