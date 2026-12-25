---
status: accepted
date: 2026-12-06
---

# Measure one representative of proven duplicate edits

## Context

A failed guard restricts the inputs reaching later guards.
Two edits can also select the same branch for every input while both change the original result.
A suite can read the active mutant ID and distinguish the two executions.

## Decision

Compare each simultaneous substitution with the original or a second substitution in the same typed condition.
Require matching first demands and destinations, including the identity of the opaque branch and its arguments.
Use the current source and compiler interface to identify every installed switch in each contributing compilation.
Admit user rewrite rules only when every consuming compilation disables them.

## Alternatives

Individual execution remains the default and measures ID-sensitive suites.
Copying a representative's verdict would attribute an observation to a process that never ran.

## Consequences

With `--group-duplicates`, use the smallest selected ID as the representative when baseline coverage agrees.
Count its conclusive result once and link each skipped duplicate to the representative.
An inconclusive representative requires individual execution.

## Confirmation

Count process launches and compare directly edited programs at both optimization levels.
Revisit the projection when GHC changes its typed guards or dictionary evidence.
