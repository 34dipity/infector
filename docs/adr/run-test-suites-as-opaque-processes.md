---
status: proposed
date: 2026-11-30
---

# Run test suites as opaque processes

## Context

The contract promises any `exitcode-stdio-1.0` suite without test-code changes, whatever its framework.

## Decision

Each suite is an opaque process whose exit status zero means pass.
Each run gets a fresh process group, input from `/dev/null`, separate output files, and its own `TMPDIR` and `HPCTIXFILE`.
The `--test-wrapper` capture keeps the working directory, arguments, and cabal's changes: set values, composed search paths, and removals.
Salted fingerprints find them, so no inherited value persists under its own name.

## Alternatives

Adapters for tasty and hspec could run single test cases faster, but only for those frameworks.

## Consequences

Mutants rerun whole suites until one kills them, so suite duration drives campaign time.

## Confirmation

Experiment 4's replayed capture passed a data-file test that needs `<pkg>_datadir`.
The contract suite pins arguments, directory, environment, input, output files, statuses, signals, descriptors, and broken-pipe disposition.
The verifier's real-cabal gate under `env -i` left no inherited value in infector's files.
Its cabal set two variables, changed no search path, and removed nothing.
Real-cabal composed and removed channels, subdirectory and multi-package spellings, Linux, process groups, and grandchild termination stay open under the [roadmap](../roadmap.md#verification).
Reconsider if suite duration dominates real campaigns.
