---
status: proposed
date: 2026-12-26
---

# Select suites after capturing every suite

## Context

The seven suites of this repository take 85 minutes together, and the unit suite alone takes 15 seconds.
`--suite` names the suites to run.

## Decision

Cabal builds and captures every suite, and infector then keeps the named ones for the baselines and the mutants' runs.
The check of the names reads cabal's dry run, so an unknown id ends the run before the build for the tests.
The journal's inputs and executables still cover every suite.

## Alternatives

Passing the names to cabal would skip the build of the other suites.
The captures would then lack those suites, and each change of suites would change the journal's inputs.
Running every suite keeps the 85 minutes.

## Consequences

A selection pays for the build of every suite.
Campaigns with different suites share their records.
`not-reached` speaks for the named suites alone, so the report lists them.

## Confirmation

Scenario cases pin the runs, the unknown id, and the shared journal, and an end-to-end case runs one suite of two.
Reconsider when the build of unnamed suites outlasts the campaign.
