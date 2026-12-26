---
status: accepted
date: 2026-12-06
---

# Lex the replacement minus in context

## Context

With `NegativeLiterals`, GHC reads `a-1` as subtraction and `a -1` as a call to `a` with a negative literal.
Both expressions have a digit after the sign.

## Decision

Lex the replacement at the mapped operator position using the module's parser options and the surrounding compiler input.
Accept an infix minus token when the surrounding expression or section admits subtraction.
Keep the existing check that replays a preprocessed edit.

## Alternatives

Maintaining separate character rules duplicates GHC's treatment of comments and extension combinations.
Parsing the whole module for each occurrence repeats work unrelated to the token.

## Consequences

The lexer entry point is specific to the supported GHC release.
Revisit the decision if another operator requires parser context to distinguish its meanings.

## Confirmation

Compare manifests and active runs with ordinary builds of the edited sources for infix expressions and sections at both optimization levels.
The [GHC manual](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/negative_literals.html) specifies the closing-token rule.
