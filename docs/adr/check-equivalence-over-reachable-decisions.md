---
status: accepted
date: 2026-12-06
---

# Check equivalence over reachable decisions

## Context

Boolean expressions, opaque branches, and guarded comparisons expose a result and an ordered sequence of first demands.
Exhaustive enumeration visits assignments with identical short-circuit traces.
Guard order determines which expression Haskell evaluates next.
[Haskell 2010, case expressions](https://www.haskell.org/onlinereport/haskell2010/haskellch3.html#x8-460003.13).

## Decision

Use decision trees with finite domains per key, operand demands at tests, and results at leaves.
Advance both trees together under shared restrictions on each tested key.
Accumulate first demands once per prefix and compare results or branch labels at the leaves.

## Alternatives

Exhaustive enumeration gives a small independent reference.
Normalizing complementary predicates avoids enumeration when the resulting syntax matches.
A decision diagram could merge shared suffixes through interning and a variable order.

## Consequences

Adding a predicate expressible with the existing decisions requires a translation and a proof of its evaluation order.
Distinct affine forms have independent domains, and the number of reachable paths can grow exponentially.

## Confirmation

Prove that each checker agrees with exhaustive search or probing each possible label.
Exercise both a reachable disagreement and an excluded boundary behind a chain of short-circuit tests.
Reconsider suffix sharing if workloads with many independent reachable paths dominate proof time.
