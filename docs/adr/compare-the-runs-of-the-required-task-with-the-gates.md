---
status: accepted
date: 2026-12-25
---

# Compare the runs of the required task with the gates

## Context

For an ordinary change the required job installs no GHC, so `check:ci` restates six gates as a shell script.
Unchecked, the script omitted `-no-color` and four arguments of `zizmor`.
This record extends [write project automation in Haskell](write-project-automation-in-haskell.md).

## Decision

A case of the suite `gates` runs the script in a scratch repository, where stand-ins record each command line.
It compares each tool, its arguments, and its files with the runs that the six gates plan.
Both sides then start the same command lines over the tracked files.

## Alternatives

Rendering the script from the gates needs a shell form of each selection.
Running `repository-gates` in the job costs a build per pull request.
Leaving the script unchecked repeats that drift.

## Consequences

A change of one side alone fails `mise run test:gates`, which needs `git` and `sh`.
The required check loses each source outside the listed directories, so another case holds every package source below a default target.

## Confirmation

The case failed on the script of `main` and after one lost argument or directory on either side.
Reconsider when the required job builds the policy package.
