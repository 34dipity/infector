---
status: accepted
date: 2026-12-04
---

# Validate all replacements at a source occurrence

## Context

Changing `age >= limit` to `age > limit` changes the equality boundary.
Changing it to `age < limit` changes which ages pass.
The two edits can produce different verdicts from one suite.

## Decision

Check every matching catalog entry using the original typed occurrence.
Record a rejection for each invalid edit and give each valid edit its own mutant ID and guard.
Nest the guards at the [function head](switch-at-the-function-head.md) so the arguments appear once.

## Alternatives

Choosing the first match saves checks but lets catalog order hide an edit.
Compiling a copy per edit preserves each behavior but repeats the project build.

## Consequences

A baseline that demands the occurrence reaches all its guards.
Replaying one ID selects its replacement and records a witness for that ID.

## Confirmation

Compare each active ID with a build of its source edit, including an occurrence with a rejected sibling.
Reconsider guard nesting if measured costs make it impractical for larger catalogs.
