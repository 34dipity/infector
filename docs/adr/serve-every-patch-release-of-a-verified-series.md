---
status: proposed
date: 2026-12-12
---

# Serve every patch release of a verified series

## Context

The CLI served only the two tested toolchains that [Resolve the plugin library with the project compiler](resolve-the-plugin-library-with-the-project-compiler.md) allowed.
GHC 9.14.2 with cabal-install 3.16.1.0 got no campaign, though crossed pairs gave equal reports.
The CLI reads cabal-install's plan and package databases, which an unverified series can change.

## Decision

The CLI serves a toolchain when its GHC series and its cabal-install series are both verified.
Any combination and any patch release of those series qualify, except cabal-install 3.16.0.0, whose `cabal path` reports no binary interface tag.
The verified series are GHC 9.10, 9.12, and 9.14 and cabal-install 3.16 and 3.18.
The refusal names the found versions and the served releases.

## Alternatives

Exact pairs refuse working toolchains and need a release for each patch.
Accepting any version lets an unverified series give wrong results without a warning.

## Consequences

The plugin's bounds admit the boot packages of each verified series' first release.
An untested patch release can fail, and its failure shows as a build error of the plugin.

## Confirmation

The compatibility tasks run a campaign under two releases of each GHC series.
Reconsider when a patch release changes a verdict.
