---
status: proposed
date: 2026-12-12
---

# Report an interrupted campaign and end by its signal

## Context

Signals ended campaigns without reports or left suites running.

## Decision

infector records the first `SIGINT`, `SIGQUIT`, `SIGTERM`, or `SIGHUP`, and ignores another within a second.
Waits for the lock, a child, or its output then end the child's group and answer as interrupted.
Suites and read-only helpers get `SIGKILL`.
Cabal's own session gets `SIGTERM`, and after two seconds `SIGKILL` only while infector hasn't reaped cabal itself.
The core reports undecided mutants as `pending` and journals no signal-ended run.
infector ends by any recorded signal, so shells report 128 plus its number.
Process 1 exits with that number.
Inherited ignored `SIGHUP` and `SIGTERM` stay ignored.

## Alternatives

A main-thread exception loses the core's report.
Exiting with 130 hides the signal.
A grace for suites delays every interruption.

## Consequences

`SIGKILL` of infector leaves the running suite.
A blocked write waits for a second signal.
`SIGTSTP` stops infector alone.
Nothing under cabal can prompt through `/dev/tty`.

## Confirmation

Whole runs send each signal at five points and find no process left.
A cabal ignoring `SIGTERM` ends after the grace.
Reconsider when suites need a grace.
