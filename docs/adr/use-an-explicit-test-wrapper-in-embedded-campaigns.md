---
status: accepted
date: 2026-12-05
---

# Use an explicit test wrapper in embedded campaigns

## Context

Cabal invokes the selected test wrapper to capture each suite's arguments and environment.
A separate Haskell program that called the CLI entry point received the wrapper invocation itself and failed the campaign.

## Decision

Let a library caller supply the Infector executable and typed campaign options.
Resolve the wrapper path in the project and run the same campaign program as the CLI.
The CLI supplies its own executable because it implements the capture protocol.

## Alternatives

Searching for a program named after the caller would also select unrelated executables.
Starting the entire CLI as a subprocess would require the caller to decode its result.

## Consequences

Consumers can declare the matching executable in Cabal's `build-tool-depends` and read the campaign summary in their own process.
Cabal must be able to execute the wrapper when it starts the test suites.

## Confirmation

Build a separate Cabal executable using the release archives and give it the matching Infector build tool.
Run the eligibility fixture and inspect the killed and survived counts through the library.
