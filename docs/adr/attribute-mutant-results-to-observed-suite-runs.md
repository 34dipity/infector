---
status: accepted
date: 2026-12-04
---

# Attribute mutant results to observed suite runs

## Context

Two suites can reach a mutant while one detects it.
A QuickCheck suite can print a shrunk counterexample when its property fails.

## Decision

Keep each executed suite's identity, observation, and output paths when the runner collects its activation witness.
Use the same verdict rule for classification and attribution.
Show the output paths of the run that explains the result.
Keep framework output in the captured files.

## Alternatives

Baseline reach includes suites that the scheduler skips once a test detects the mutant.
Parsing test output would couple the runner to each framework's presentation.

## Consequences

The runner retains one small record per executed mutant and suite.
The output files belong to the current run directory.

## Confirmation

Replay a mutant with a passing suite followed by a failing property and read the counterexample from the named file.
Reconsider retention if applications need to query historical logs after a new campaign.

[QuickCheck results and shrinking](https://hackage-content.haskell.org/package/QuickCheck-2.19.0.0/docs/Test-QuickCheck.html)
