---
status: accepted
date: 2026-12-02
---

# Scan the freeze file offline with osv-scanner

## Context

No check compares the freeze file with the Haskell advisories.
The verdict changes whenever an advisory appears, so it can't gate `check`.

## Decision

`repository-gates advisories` runs the pinned `osv-scanner`, and every scan passes `--offline` and `--config /dev/null`.
It refreshes the database, requires a known advisory in a fixture, scans the freeze file, and counts its packages.
Each ignore is an entry of the policy list for one advisory on one package.
It holds only while the finding has no fixed release, and a gate checks its lint restrictions.

## Alternatives

The scanner's `IgnoredVulns` keys an ignore by advisory alone, which hid `toml-reader` 0.1.0.0, and loads from beside a scanned file.
`MangoIV/cabal-audit` has only a rolling pre-release, `nightly`, and checks the cabal build plan.
hsec-tools reads no freeze file.
Grype and Trivy hold no Haskell advisories.

## Consequences

The scan misses cabal-install and system libraries, and reaches the compiler only through `ghc`.
The database ages between online refreshes, and `/dev/null` limits the command to POSIX.

## Confirmation

Recorded scans pin each step, a stand-in pins the flags and order, and osv-scanner 2.7.1 passed them.
Reconsider when a `MangoIV/cabal-audit` release reads freeze files.
