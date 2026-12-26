---
status: accepted
date: 2026-12-04
---

# Select mutable sources from Cabal's configured branches

## Context

A package can provide the same module in different directories under a flag.
Requiring a manifest from the inactive directory stops a campaign whose tests passed.

## Decision

Use the flags, target platform, and compiler from Cabal's plan to resolve each package description with Cabal's `finalizePD`.
Require a manifest for each mutable source in the selected components.
A single unconditional library whose tests depend on it can still skip the planning invocation.

## Alternatives

Taking the union of branches and accepting whichever manifests appear would also accept a missing manifest for an active module.

## Consequences

Changing a flag can select a different source file and change the session passed to the plugin.
Conditional packages need a dry run before the instrumented build.

## Confirmation

The Cabal acceptance fixture selects one of two implementations with a flag and checks the reported path after the flag changes.
Revisit the decision if Cabal exposes the resolved module paths directly in its build plan.

[Cabal package configurations](https://cabal.readthedocs.io/en/3.16/cabal-package-description-file.html#configurations)
