---
status: accepted
date: 2026-12-04
---

# Read manifests from active Cabal build outputs

## Context

Cabal 3.16.1.0 caches builds by optimization setting.
Local builds share a unit ID and package database.
Restoring a cached setting can link tests with another build's library.

## Decision

Use the test dependency closure from Cabal's plan, including local build tools.
Before linking, check the libraries' registered import directories.
A mismatch invalidates the selected unit's [cached registration](https://github.com/haskell/cabal/blob/cabal-install-v3.16.1.0/cabal-install/src/Distribution/Client/ProjectBuilding/PackageFileMonitor.hs#L75-L77) so Cabal registers its library again.
After building, read manifests under each unit's `build` directory.
Skip symbolic links below the build root and check manifest agreement across current outputs.

## Alternatives

Walking a whole unit includes nested, inactive configurations.
Timestamps can't identify the linked library.

## Consequences

Profiles reuse compiled objects.
Registration recovery depends on Cabal's in-place database layout.

## Confirmation

Switch a conditional import and optimization setting, then restore both.
Each run must measure the comparison compiled for its setting.
