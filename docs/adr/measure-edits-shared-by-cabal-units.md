---
status: accepted
date: 2026-12-04
---

# Measure edits shared by Cabal units

## Context

The normal and test libraries in containers compile different [implementations of `showsPrec`](https://github.com/haskell/containers/blob/953428ad079d5708df696442f9bdeaccd1acfc6c/containers/src/Data/Sequence/Internal.hs#L925-L932) from the same file.
Only the normal library instruments the comparison.
Both libraries instrument the subtraction in `chunksOf`.

## Decision

Require agreement between manifests for one Cabal unit.
Across units, measure a source edit when every unit that compiled the file instrumented the same edit.
Report partial instrumentation with the missing units and accept baseline traces from every installed switch.

## Alternatives

A union of switches could measure a different program from the source patch if another unit resolves the same token to a different definition.
Requiring the entire file to agree hides independent edits such as the subtraction in `chunksOf`.

## Consequences

A conditional edit can remain unmeasured even when preprocessing removes the entire branch in one build.
Conflicting records with one mutant ID still fail the campaign.

## Confirmation

Replay a shared edit and a partial edit in a file built with two sets of preprocessor flags.
Revisit partial edits when a build can show that the physical patch leaves its preprocessed source unchanged.
