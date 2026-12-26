---
status: accepted
date: 2026-12-04
---

# Verify edits in literate Haskell

## Context

Cabal selects literate modules as mutable sources.
GHC extracts their code before parsing it.
Comparing the whole input buffer with the written file rejects operators in both bird tracks and LaTeX code blocks.

## Decision

Read the line markers from GHC's input.
Replay each candidate edit through the module's literate preprocessor and through the C preprocessor when enabled.
Require the result to match the original compiler input with the reported token replaced.

## Alternatives

A separate parser for bird tracks and code blocks would have to reproduce GHC's preprocessing options and filename handling.
Matching the token alone could accept a replacement that a macro changes.

## Consequences

Each candidate costs one more preprocessing pass through the configured tools.
Custom source filters without a verified mapping continue to produce rejections.

## Confirmation

Compare active switches with ordinary builds of the edited literate sources.
Reconsider replay if GHC exposes a source map that also verifies replacements.
GHC documents the phase order in its [driver implementation](https://downloads.haskell.org/ghc/9.14.1/docs/libraries/ghc-9.14.1-da80/src/GHC.Driver.Pipeline.Execute.html#runUnlitPhase).
