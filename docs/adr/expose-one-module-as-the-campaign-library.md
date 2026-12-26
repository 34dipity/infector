---
status: accepted
date: 2026-12-23
---

# Expose one module as the campaign library

## Context

The `infector` library exposed 38 modules, and dependents bound it by its [major version](keep-feature-releases-within-major-version-bounds.md).
`RunOutcome` gained a constructor after 0.1.0, and the release proposal still named 0.1.1.

## Decision

Move every module to the private sublibrary `internal`, which withdraws the [exposed protocol modules](expose-the-protocol-types-used-by-campaign-clients.md).
Expose the module `Infector` with the campaign entry points, their options, and their result types.
Mark the change as breaking, so that Release Please proposes 0.2.0.

## Alternatives

Releasing the 38 modules as 0.2.0 lets each later internal change break the bounds again.
Public modules with the earlier names over `mixins` keep client imports, but GHC 9.14.2 then reports an unused package.

## Consequences

A client imports `Infector` and can no longer build a guarded supervisor.
The documentation driver adds the interface of `internal`, which [Cabal omits](https://github.com/haskell/cabal/issues/11475).
The archive lists the sources that define public types.

## Confirmation

The distribution suite runs a campaign from a separate package and refuses an import of `Infector.Core.Report`.
It requires documentation for every top-level export.
Reconsider when a client needs a type that `Infector` hides.
