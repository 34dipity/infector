---
status: accepted
date: 2026-12-06
---

# Check every switch before skipping tests

## Context

Counting one proof twice can hide a missing switch.

## Decision

Number the installed switches for each mutant in each compiled module.
Require every position exactly once across the regions that agree with their simultaneous edit.
Use the extracted Rocq checker for Boolean demand, branches with opaque results, and affine arithmetic over the standard Haskell `Integer` instance.
The compiler identifies the operations and the build attests the resulting manifest.

## Alternatives

Running each mutant gives a measurement at the cost of starting its suites.
Comparing sampled inputs can miss an exception, divergence, or an integer boundary.

## Consequences

Older manifests still describe measurable mutants.
Unsupported expressions and incomplete evidence also require measurement.

## Confirmation

Compare direct source edits at both optimization levels, check the extracted code, and count suite launches.
Revisit the projection when GHC changes the typed representation of a supported operation.
