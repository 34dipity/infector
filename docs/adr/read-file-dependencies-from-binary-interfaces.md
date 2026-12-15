---
status: proposed
date: 2026-12-15
---

# Read file dependencies from binary interfaces

## Context

GHC [prints a path verbatim](https://github.com/ghc/ghc/blob/ghc-9.12.4-release/compiler/GHC/Iface/Load.hs#L1201-L1204) between quotes.
One path can span lines that look like separate file entries.
Rejecting every entry at a broken line can discard a genuine manifest.

## Decision

Keep the [manifest registration decision](record-mutation-manifests-in-ghc-interfaces.md) and replace its text lookup.
Ask the project compiler to [read the interface](https://github.com/ghc/ghc/blob/ghc-9.14.2-release/compiler/GHC/Iface/Load.hs#L1107-L1114) and return the source fingerprint and each file dependency as structured data.
Match a manifest or rule witness only by its exact path and fingerprint in one record.

## Alternatives

A line parser can't recover boundaries that the printer omits.
Linking the CLI to one version of the `ghc` package would tie it to that compiler's interface format.

## Consequences

Evaluating a fixed expression requires a compiler with an interpreter and adds startup time per distinct interface.
The campaign can reuse the result while the interface fingerprint matches.

## Confirmation

Check all supported compilers with a genuine file dependency beside an unrelated multiline path.
Confirm that text inside a path never supplies a missing manifest or rule witness.
Revisit the query if GHC provides a structured batch command.
