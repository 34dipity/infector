---
status: proposed
date: 2026-12-12
---

# Report each measured mutant while the campaign runs

## Context

A campaign wrote nothing between cabal's last line and its final report.
A user couldn't tell a slow suite from a hang.
Progress must change no result or exit status and keep the core pure.

## Decision

The program requests each write through `WriteProgress`, and the interpreter drops lines that standard error can't take.
The lines name the phase, each suite's baseline and deadline, and each measured mutant at its decision.
`MutantDecided` places a mutant's line between its last run and the next mutant's first.

## Alternatives

Silence until the report makes a long campaign look like a hang.
A redrawn progress bar needs a terminal and erases finished results.
A write outside the program would hide the lines' order from the model world.

## Consequences

Standard error holds more lines, and tests mask their times.

## Confirmation

Model-world scenarios pin each line's text and place.
A whole run pins that a line arrives before the next run and that a closed pipe changes nothing.
Reconsider when suites run in parallel or a consumer needs machine-readable progress.
