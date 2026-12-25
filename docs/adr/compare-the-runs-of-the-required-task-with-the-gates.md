---
status: proposed
date: 2026-12-25
---

# Compare the runs of the required task with the gates

## Context

The required job installs no GHC, so `check:ci` restates six gates as a shell script.
Unchecked, the script omitted `-no-color` and four arguments of `zizmor`.
This record extends [write project automation in Haskell](write-project-automation-in-haskell.md), which keeps each task a thin call.

## Decision

A case of the suite `gates` runs the script in a scratch repository, where stand-ins record each command line.
It compares each tool, its arguments, and its files with the runs that the six gates plan.
The script names its configuration below `$PWD`, so no difference remains to name.

## Alternatives

Rendering the script from the gates needs a shell form of each selection.
Parsing the script compares text, not the files that git selects.
Running `repository-gates` in the job costs a build per pull request.
Leaving the script unchecked repeats that drift.

## Consequences

The case needs `git` and `sh`, and a change of one side alone fails `mise run test:gates`.

## Confirmation

The case failed on the script of `main` and after one lost argument or directory on either side.
Reconsider when the required job builds the policy package.
