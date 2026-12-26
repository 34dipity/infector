---
status: accepted
date: 2026-12-08
---

# Keep feature releases within major version bounds

## Context

Hackage accepts each version once.
Dependents bound Infector by the major version A.B of the [Package Versioning Policy (PVP)][pvp].
From 1.0.0, Release Please bumps the second component for a feature, so `^>=1.0.0` excludes it.

## Decision

Start both packages at 0.1.0 with `bump-minor-pre-major` and `bump-patch-for-minor-pre-major`.
A breaking change then bumps the PVP major version, and features and fixes bump the third component.

## Alternatives

1.0.0 under the default rules moves the major version with every feature.
0.1.0.0 matches `cabal init`, but [Release Please reads three components](https://github.com/googleapis/release-please/blob/v17.6.0/src/version.ts), so it needs another version tool.

## Consequences

Reaching 1.0.0 needs a [`Release-As` footer](https://github.com/googleapis/release-please/blob/v17.6.0/README.md#how-do-i-change-the-version-number).
A dependent reads the changelog to tell features from fixes.

## Confirmation

The distribution suite checks that both archive versions and release tags match `version.txt`.
Reconsider before 1.0.0, when features would again move the major version.

[pvp]: https://pvp.haskell.org/
