---
status: accepted
date: 2026-12-05
---

# Swap the two constructors of a local enumeration

## Context

A test of `opposite North` can pass when `opposite South` returns the wrong direction.
Both expressions use constructors that the module declares, so a catalog of Prelude names misses the edit.
The [Haskell 2010 Report](https://www.haskell.org/onlinereport/haskell2010/haskellch4.html) describes how a data declaration introduces constructors.

## Decision

Use GHC's type declarations to pair the two named, nullary constructors of a monomorphic enumeration in its defining module.
Submit each direction to the same scope, source, and type checks as a Boolean replacement.

## Alternatives

Pairing all constructors in scope would include constructors of different types and constructors that require arguments.
For a type with three constructors, enumerating all pairs would add two mutants at each occurrence.

## Consequences

Each eligible expression gains one alternative.
An enumeration can use the operator without defining an `Enum` instance.

## Confirmation

At both optimization levels, compare an active mutant with an ordinary build of its reported edit.
Check that a test of the second direction kills the surviving mutant under the same ID.
Revisit the local scope when an imported enumeration supplies a reproducible missed assertion.
