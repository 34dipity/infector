---
status: accepted
date: 2026-12-04
---

# Publish the plugin registration after an offline build

## Context

GHC package registrations can contain absolute build paths.
Concurrent or interrupted builds must leave a usable cache.

## Decision

Read `compiler.path` and `compiler.abi-tag` with `cabal path --compiler-info --output-format=json`.
Lock the cache entry for the compiler tag and bundled sources.
Check the plan, registration, and package cache before reuse.
Build offline in a fresh directory with the selected compiler and a repository-free configuration.
Publish the verified registration by atomically replacing the link.

## Alternatives

Renaming the completed build directory can invalidate the absolute paths recorded by Cabal.
Sharing a build directory lets an interrupted process's child overwrite a later build.

## Consequences

Published build paths remain stable across campaigns.
An abrupt termination can leave an unpublished directory that consumes disk space.
Reconsider the directory layout if Cabal provides relocatable in-place registrations.

## Confirmation

Exercise cold, concurrent, and warm runs with Cabal.
Repeat after interruption and after removing cache metadata.
Load the registration from an independent project.
