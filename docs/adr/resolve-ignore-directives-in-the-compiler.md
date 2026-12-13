---
status: proposed
date: 2026-12-14
---

# Resolve ignore directives in the compiler

## Context

A test needn't distinguish behavior that a library leaves unspecified.
Reviewers need the excluded edits and the reasons for excluding them.

## Decision

Use [GHC's tokens](https://github.com/ghc/ghc/blob/ghc-9.14.2-release/compiler/GHC/Parser/Lexer.x) to recognize whole-line [Haskell comments](https://www.haskell.org/onlinereport/haskell2010/haskellch2.html).
Require a reason after the command and any bracketed list of operator IDs.
`ignore-next` covers edits starting on the next line of code.
`ignore-binding` covers one binding from the renamed syntax tree.
Record each directive's location, reason, and matching IDs in the manifest.

Keep instrumentation and IDs intact.
Skip a measurement only when every compiling unit agrees.
Apply exclusions before proofs and duplicate grouping.
[Report ignored edits](export-the-stryker-report-schema.md) and exclude them from the score.

## Alternatives

Searching source lines can mistake a string for a comment.
Removing instrumentation would hide the edit from reports.

## Consequences

Uncertain locations can cost extra runs.
Report directives with no matching edits as stale before narrowing the selection.

## Confirmation

Check adjacent bindings, operator filters, unit disagreement, and a selection of ignored edits alone.
Revisit if location mapping excludes unintended edits.
