# Infector user guide

Run `infector run` in the directory containing your Cabal project or standalone package.
The command builds the project, applies ignore directives, and checks the remaining selected mutations for equivalence before starting any test executable.
The default requires the tests to detect every mutation that counts toward the score.
You can [choose a score threshold](#choose-a-score-threshold) for a completed campaign.
Exit status 0 means the campaign passed, including an empty selection.
Status 1 means the score fell short.
Status 2 means the score passed or had no data, but an inconclusive result remains.
A failing baseline exits with status 3, a failing build with status 4, and an infrastructure error with status 5.
An interrupted campaign ends by its signal, as [Resume an interrupted campaign](#resume-an-interrupted-campaign) describes.
Use `infector run --mutant ID` to rerun one change after adding an assertion.
Run `infector --version` to print the installed version, and include that line in a bug report.
The CLI builds its bundled plugin automatically.
Before that step, standard error shows `infector: building the bundled plugin, or reusing its cached build`.
The first campaign for a compiler builds the plugin, and later campaigns reuse that build from the cache.
The bundled plugin serves any release of GHC 9.10, 9.12, or 9.14.
It needs cabal-install 3.16.1.0 or any later release of 3.16 or 3.18.
Under any other toolchain, including a prerelease of GHC, `infector run` exits with status 4 before it builds anything.
Its line names the versions it found and the series that the plugin serves.
Under GHC 9.8.4 with cabal-install 3.18.2.0, the line reads as follows.

```text
infector: can't load the compiler plugin: the bundled plugin requires GHC 9.10, 9.12, or 9.14 with cabal-install 3.16 (3.16.1.0 or later) or 3.18, but the campaign found ghc-9.8.4 with cabal-install 3.18.2.0
```

`infector` starts five helper commands: `cabal path`, `git`, the plugin build, `ghc --info`, and `ghc-pkg describe`.
When one of them fails, standard error shows the end of that command's own standard error, at most 4096 bytes, and then the line of `infector`.
A helper that succeeds adds no output.

If you supply `--plugin-package-db` and `--plugin-unit-id`, use a plugin that records its mutation manifests as GHC interface dependencies.
Infector loads the registered shared library and leaves package resolution to the target project.
A custom plugin receives `--require-module-option` and the session path as its external plugin options.
It must honor the module's `Infector.Plugin` session option so that Cabal configurations can turn off instrumentation.

## Look up an option

`infector --help` prints the following text on standard output and exits with status 0.
`infector run --help` and `infector help run` print the same text.

```text
Usage: infector run [--plugin-package-db DIR --plugin-unit-id ID] [--mutate-package PACKAGE] [--mutant ID] [--since REF] [--group-duplicates] [--jobs N] [--min-score PCT] [--fresh] [--report FORMAT=PATH]...
       infector --version

Find changes to Haskell source that the project's tests miss.
Skip test execution for Boolean edits proven equivalent.

  -h, --help               show this help
  --version                show the version of infector
  --plugin-package-db DIR  the package database that holds the plugin's package
  --plugin-unit-id ID      the unit id of the plugin's package
  --mutate-package PACKAGE select mutable sources from this local Cabal package
  --mutant ID              run only this mutant against the current tests
  --group-duplicates       measure one representative of proven duplicate edits
  --jobs N                 run at most N suites at once (default 1)
  --min-score PCT          fail when the score falls below PCT percent (0 to 100)
  --fresh                  reuse no journaled run and start another journal
  --since REF              select mutations on lines changed since a Git commit
  --report json=PATH       write the native report in JSON to PATH, once for each option
  --report stryker=PATH    write a Stryker mutation testing report to PATH
```

An option takes its value after `=` in the same argument or as the next argument.
A command line with an error exits with status 64 before any build.
Standard error then shows one line that names the error and the same text after it.

## Select the mutations to measure

Without a selecting option, a campaign covers every mutation in the sources of the local packages that the test suites build.
`--mutate-package`, `--mutant`, and `--since` each narrow that selection.

`--mutate-package PACKAGE` limits the mutable sources to one local Cabal package, and the test suites of every local package still run.
A name that matches no local package exits with status 64.

`--mutant ID` selects the mutation with that ID, which each report and each progress line of a measured mutant gives.
An ID that the current sources lack exits with status 64.

`--since REF` selects the mutations on the lines that differ from a commit.
It compares the working tree with one commit, the commit that Git resolves `REF` to.
The comparison reads the files as they stand, so committed, staged, and unstaged changes all count.
A line that the working tree adds or changes counts, and a removed line selects nothing.
An untracked source file counts as changed in full, unless Git ignores the file.
A commit that Git can't resolve ends the command with status 64 before any build.
Standard error then shows a line such as `infector: can't resolve the Git commit missing-commit`.

A campaign measures the mutations that every given option selects.
`--mutant` and `--since` together select the intersection, so an ID on an unchanged line selects nothing.
A selection without mutations prints `infector: 0 mutants selected` and exits with status 0.

## Ignore a mutation with a reason

Use a whole-line comment to exclude an edit when the specification lets both behaviors stand.
For example, when callers always pass unequal arguments, `>=` and `>` give the same result.

```haskell
eligible :: Int -> Int -> Bool
-- infector:ignore-next [comparison-boundary] Callers rule out ties.
eligible age minimumAge = age >= minimumAge
```

`ignore-next` covers edits that start on the next line of code.
Place it after any type signature.
The filter leaves other operators on the line active, including the replacement of `>=` with `<`.
List operator IDs in brackets, for example `[comparison-boundary, comparison-negation]`.
[Look up an operator](#look-up-an-operator) lists the IDs that a directive accepts.
Omit the list to cover every operator.

Use `-- infector:ignore-binding The order of ties can vary.` before a binding or its single-name type signature to cover all its equations and local definitions.
If a signature names two or more functions, put the comment immediately before the intended definition.
Either directive requires a reason.
A trailing comment, a blank reason, or a malformed or unknown operator list excludes nothing.
Each compilation of the file must agree on the edit and the directive.

The report keeps the ID, the status `ignored`, and the reason.
An ignored mutation contributes nothing to the score.
`--mutant ID` shows the reason without running a test.
The CLI flags a directive as stale when it matches no eligible edit in the file.
Selection by ID or changed lines has no effect on the check.
Remove stale directives to avoid excluding a future edit by accident.

## Look up an operator

Each mutation belongs to one operator, and both report formats name that operator for each mutant.
An ignore directive accepts the eleven IDs of the following list.

```text
condition-negation
enumeration-constructor
arithmetic-operator
comparison-boundary
comparison-negation
boolean-connective
fold-monoid
list-slice
integral-division
boolean-constant
extremum
```

`condition-negation` applies `not` to the condition of an `if`, a Boolean guard, a filter of a list comprehension, or an operand of `&&` or `||`.
`enumeration-constructor` replaces each constructor of a two-constructor type with the other one, in an expression of the module that declares the type.
The type takes no parameter, and neither constructor takes a field or has an operator name.
Each of the nine other operators replaces one Prelude name with another.
Each row of the following list gives the operator's ID, the original name, the replacement, and a GHCi expression.
The expression pairs the result of the original name with the result of the replacement, so its two components differ.

```text
arithmetic-operator  +          -          ((2 :: Int) + 1, (2 :: Int) - 1)
arithmetic-operator  -          +          ((2 :: Int) - 1, (2 :: Int) + 1)
comparison-boundary  <          <=         ((18 :: Int) < 18, (18 :: Int) <= 18)
comparison-boundary  <=         <          ((18 :: Int) <= 18, (18 :: Int) < 18)
comparison-boundary  >          >=         ((18 :: Int) > 18, (18 :: Int) >= 18)
comparison-boundary  >=         >          ((18 :: Int) >= 18, (18 :: Int) > 18)
comparison-negation  <          >=         ((18 :: Int) < 18, (18 :: Int) >= 18)
comparison-negation  >=         <          ((18 :: Int) >= 18, (18 :: Int) < 18)
comparison-negation  >          <=         ((18 :: Int) > 18, (18 :: Int) <= 18)
comparison-negation  <=         >          ((18 :: Int) <= 18, (18 :: Int) > 18)
comparison-negation  ==         /=         ((18 :: Int) == 18, (18 :: Int) /= 18)
comparison-negation  /=         ==         ((18 :: Int) /= 18, (18 :: Int) == 18)
boolean-connective   &&         ||         (False && True, False || True)
boolean-connective   ||         &&         (False || True, False && True)
fold-monoid          all        any        (all id ([] :: [Bool]), any id ([] :: [Bool]))
fold-monoid          any        all        (any id ([] :: [Bool]), all id ([] :: [Bool]))
fold-monoid          and        or         (and [], or [])
fold-monoid          or         and        (or [], and [])
fold-monoid          sum        product    (sum ([] :: [Int]), product ([] :: [Int]))
fold-monoid          product    sum        (product ([] :: [Int]), sum ([] :: [Int]))
list-slice           take       drop       (take 1 [1,2,3 :: Int], drop 1 [1,2,3 :: Int])
list-slice           drop       take       (drop 1 [1,2,3 :: Int], take 1 [1,2,3 :: Int])
list-slice           takeWhile  dropWhile  (takeWhile even [2,4,3,6 :: Int], dropWhile even [2,4,3,6 :: Int])
list-slice           dropWhile  takeWhile  (dropWhile even [2,4,3,6 :: Int], takeWhile even [2,4,3,6 :: Int])
integral-division    div        mod        (div (-7 :: Int) 3, mod (-7 :: Int) 3)
integral-division    mod        div        (mod (-7 :: Int) 3, div (-7 :: Int) 3)
integral-division    quot       rem        (quot (-7 :: Int) 3, rem (-7 :: Int) 3)
integral-division    rem        quot       (rem (-7 :: Int) 3, quot (-7 :: Int) 3)
boolean-constant     True       False      (True, False)
boolean-constant     False      True       (False, True)
extremum             min        max        (min (2 :: Int) 7, max (2 :: Int) 7)
extremum             max        min        (max (2 :: Int) 7, min (2 :: Int) 7)
extremum             minimum    maximum    (minimum [2,-4,7 :: Int], maximum [2,-4,7 :: Int])
extremum             maximum    minimum    (maximum [2,-4,7 :: Int], minimum [2,-4,7 :: Int])
extremum             minBound   maxBound   (minBound :: Ordering, maxBound :: Ordering)
extremum             maxBound   minBound   (maxBound :: Ordering, minBound :: Ordering)
```

The plugin refuses a replacement that it can't embed, such as a name out of scope at the occurrence.
A refused replacement is no mutant, so no test runs for it and the score leaves it out.
The native report lists each refused replacement under `rejected` of its file with a reason code in `reason`, such as `replacement-not-in-scope`.
When an entry carries an `id`, `infector run --mutant` with that ID exits with status 64 and prints the reason code.

## Skip tests for equivalent mutations

Run `infector run --report json=report.json` to record which mutants are equivalent.
An empty selection or a selection of ignored and equivalent mutants alone gives status 0 without starting a test executable.
If any mutant needs measurement, each suite runs twice with tracing and then tests the unproven mutants it reached.
A failed baseline stops the campaign with status 3.
While a campaign runs, standard error shows its phase, each suite's longer baseline time with its deadline, and the number of mutants to measure.
Each measured mutant then gets a line once the campaign decides its status, such as `infector: [1/2] survived src/Eligibility.hs:4:31 3675ea67442a428a 0.2 s`.
An empty package or changed-line selection prints `0 mutants selected`.
An absent `--mutant ID` exits with status 64 and identifies the missing ID.

The checker compares the Boolean result and the order of first demands on local variables.
For example, replacing `p && p` with `p || p` preserves both, including when evaluating `p` throws or diverges.
The fragment includes Boolean literals, local variables, Prelude negation and connectives, and conditionals within 64 nodes and eight variables per expression.
An edit that changes short-circuit demand requires measurement even when its truth table stays the same.

The checker can also prove that an edit lies in an unreachable branch of an `if` or an exhaustive `case` on `Bool`.
In `if p then x else if p then x + 1 else x`, the edit to `x + 1` can never affect the result.
The checker follows guards in source order, including short-circuit tests and exhaustive matches on `compare`.
After a guard handles `x == y`, replacing the next guard `x < y` with `x <= y` selects the same branch for standard `Int`, `Word`, `Char`, and `Integer` values.
For standard `Integer` arithmetic, the checker compares sums and differences of up to eight variables.
For example, `x + x < y + y + 1` agrees with `x + x <= y + y + 1` because an even integer and an odd integer always differ.
The arithmetic proof requires the standard `Integer` dictionary.
For example, a reachable `Double` edit from `x + 0` to `x - 0` changes the sign of zero when `x` is negative zero.
Each build unit must supply evidence covering every numbered switch exactly once.
When a project uses custom rewrite rules, build the library and its consumers with `-fno-enable-rewrite-rules` for the checker to certify an edit.

Native format 2 records `baseline` as `not-run` when no suite ran and counts certified mutants as `equivalent`.
Its score divides kills by the total number of killed, surviving, and unreached mutants.
Stryker displays a certified edit as `Ignored` with reason `equivalent`.

## Measure one representative of duplicate mutations

Use `infector run --group-duplicates` to measure the smallest selected ID among edits proven to have the same effect in a condition.
The campaign compares the suites that reached each edit and requires a `killed` or `survived` result for the representative.
Each skipped ID appears as `duplicate` with a `duplicate-of` ID in native format 3 and as `Ignored` with the representative's ID in Stryker.
The representative contributes once to the score.
The default measures each ID independently, including when a suite reads `INFECTOR_ACTIVE`.
Use `--mutant ID` to measure any member on its own.

## Choose a score threshold

Use `infector run --min-score 75` to require a score of at least 75%.
Enter a number from 0 to 100 without `%`.
The CLI accepts both `--min-score 65.625` and `--min-score=65.625`.

Divide the number of kills by the total number of killed, surviving, and unreached mutants.
With 21 kills among 32 mutants, `--min-score 65.625` passes.
The same counts fall short of 65.626%.
The comparison uses the exact counts.
The score excludes ignored mutants, equivalent mutants, and skipped duplicates.
An inconclusive result stays outside the score and still gives status 2 if the score passes.
The CLI reports no data when the denominator is zero.
An inconclusive result then gives status 2.
Otherwise the command exits with status 0.

Changing the threshold reuses eligible journal entries.
The native report records the resulting exit code.
Stryker's display thresholds stay the same.
An interrupted campaign keeps its signal even if the partial score meets the threshold.

## Run independent mutations in parallel

Use `infector run --jobs 2` to run up to two test suites at once.
The limit includes separate copies of the same suite testing different mutations.
Each mutation runs in one suite at a time and stops at the first detection.
The default is `--jobs 1`.
The limit leaves [Cabal's build jobs](https://cabal.readthedocs.io/en/stable/cabal-project-description-file.html#cfg-field-jobs) unchanged.

When mutations can run together, the CLI checks for interference after the two isolated baselines.
It prints the number of suites and the concurrency limit before running them together without a mutation.
If a suite fails the concurrent check, its measurements run alone.
If a test times out under load, the CLI runs it alone before trying another suite for the same mutation.
The journal keeps the result of the isolated run.
Each run has separate output, temporary files, and coverage data.
Tests still share the project's files and external services.
Use `--jobs 1` for suites that depend on exclusive access to a port or database.

Progress follows the order of decisions.
You can change the limit when you resume a campaign.

## Resume an interrupted campaign

The CLI saves each reusable result in `dist-infector/infector/journal.jsonl` before another mutation can use its slot.
An interrupted run and a timeout awaiting confirmation have no record.
A journaled run survives a killed `infector`, and after a power loss the newest runs can be missing.
A later `infector run` runs both baselines again and takes each journaled run whose inputs still match instead of running it again.
The inputs are the `infector` executable, the plugin, the compiler, the build's units and manifests, the mutable sources, each suite's captured invocation, and the suite's executable.
If `cabal path` reports a different `abi-tag` for the compiler or stops reporting one, `infector` measures the mutants again even when you supply the plugin.
Keep the directories in `PATH` in the same order between runs.
Changing the order can make Cabal reconfigure packages even when the journal still supplies every mutant result.
A journaled run also needs a time within the suite's new deadline, or for a run that timed out, a deadline at least as long.
If a busy machine slowed a run, a shorter deadline on the next invocation can cause another measurement even when the executable stayed the same.
The selection isn't an input, so `--mutant` and `--since` keep the journal.
`--mutate-package` decides which packages the build instruments, so in a project of more than one package, another package selection reuses nothing.
Standard error names how many measured mutants the journal decides, which inputs or suite executables changed since the journal, and each suite executable that `infector` can't read.
`--mutant ID` bypasses the journal for a mutant that needs measurement.
Use `--fresh` to reuse nothing and start another journal after a change to a file that a suite reads at run time or to a variable that it inherits.

`SIGINT`, `SIGQUIT`, `SIGTERM`, and `SIGHUP` stop every active suite, and `infector` then reports what it decided.
Cabal and its compilers get `SIGTERM` first and up to two seconds to remove their unfinished files.
Cabal runs without the terminal, so a `source-repository-package` that needs a password or a passphrase can't ask for it.
Let a credential helper or an SSH agent supply the credential instead.
Before the first mutant runs, it prints one line, such as `infector: interrupted by SIGTERM before the first mutant ran`, and writes no report.
Among the mutants' runs, it prints the counts and the mutants left, such as the following two lines.

```text
infector: 20 killed, 1 survived, 44 not-reached, 24 pending
infector: interrupted by SIGINT with 24 of the 45 mutants to measure left, and the same command continues from the journal
```

Each requested report then lists undecided mutants as `pending`.
Interrupted runs leave no record.
With `--fresh`, the second line says that the same command without `--fresh` continues from the journal.
`infector` then ends by the signal, so a shell reports 130 for `SIGINT`, 131 for `SIGQUIT`, 143 for `SIGTERM`, and 129 for `SIGHUP`.
As process 1 in a container, it exits with that number instead.
A signal that comes after the last run still lets the campaign write its lines and reports, and `infector` then ends by that signal.
Another signal less than a second after the first belongs to the same interruption and changes nothing.
A second signal a second or more after the first ends `infector` and every child at once.
A `SIGHUP` or `SIGTERM` that `infector` started with ignored, as under `nohup`, stays ignored.
`SIGTSTP` stops `infector` alone, and running suites or Cabal continue.
While another campaign holds the project, `infector` prints `infector: waiting for another campaign in this project to end` and waits.

If `SIGKILL` ends the CLI, a separate guard for each active command stops its process group.
The CLI can't write an interruption report.
Run the same command again to continue from the journal.
Cleanup can't reach a process that left the group or a command whose guard also died.

## Export reports

Run `infector run --report json=native.json --report stryker=stryker.json` to capture both formats from one campaign.
Create the directory of each report path before the campaign.
`infector` makes only `dist-infector` itself, for a path such as `dist-infector/report.json`.
It reads the path as spelled, so a path that reaches or crosses `dist-infector` through `..`, a symbolic link, or another spelling of the project directory gets no such help.
Such a path needs an existing `dist-infector`, also beside another path directly in it.
`infector` checks every destination before it builds anything, and the paths outside `dist-infector` first.
A destination in a missing directory ends the run with status 5 and a line such as `infector: can't resolve the report destination /work/missing/report.json`.
A run that a path outside `dist-infector` ends that way makes no file and no directory.
Each format includes the source used to check the manifest and the same mutant IDs.
The native report records each suite's outcome under the mutant's `runs` field.
Stryker reports use schema version `"2"` and display thresholds of 60 and 80.
The campaign exit code depends on the native results.
The native report uses format 5 for an `ignore-reason` on a mutant or `stale-directives` on a file.
Stryker shows the reason in `statusReason` for each ignored mutant.
An interruption with undecided mutants uses native format 4 or 5 and counts them as `pending` in the `summary`.
The Stryker report shows each undecided mutant as `Pending`.
The native report of an interrupted campaign records 128 plus the signal number as its `exit-code`.

## Check a pull request

A check of a pull request measures the mutations on the lines that the pull request changes.
Run the following command in a clone that has the head of the pull request checked out.

```sh
infector run --since "$(git merge-base origin/main HEAD)" --min-score 80 --report json=dist-infector/report.json
```

Replace `origin/main` with the base branch of the pull request and `80` with your threshold.
Without `--min-score`, the tests must detect every mutation that counts toward the score.

Pass the merge base of the base branch and the head, which `git merge-base` prints.
`--since` compares the working tree with that one commit, so the commit decides which lines count.
From the merge base, the lines that differ are the lines that the pull request changes.
From the tip of a base branch that gained commits after the fork, they also include lines that the base branch alone changed.
The working tree still holds the old text of such a line, so the line differs from the tip.

The job must fetch the base branch and the history of both branches down to their merge base.
A clone of the whole history holds both, and `actions/checkout` makes one with `fetch-depth: 0`.
In a clone that lacks that history, `git merge-base` prints nothing, and `infector` exits with status 64 for the empty value.

The job reads the exit status of the command.
Status 0 means that the changed lines passed, including a pull request that changes no mutable line.
Status 1 means that the score fell short of the threshold.
Status 2 means that the score passed or had no data, but an inconclusive result remains.
Statuses 3, 4, and 5 mean a failing baseline, a failing build, and an infrastructure error.
Status 64 means a usage error, such as a commit that Git can't resolve.
After a completed campaign, the native report lists the selected mutants with their statuses and records the exit status as its `exit-code`.

## Build the API reference

An unpacked source distribution includes a Haddock driver.
Run the following command in its root to generate the local reference.

```sh
cabal run docs/haddock-links.hs -- build
```

Add `--haddock-for-hackage` after `build` to create a documentation archive.
The local reference links to the compiler's installed documentation.
If the compiler supplies an interface without HTML, the driver links to the matching version on Hackage.

## Run a campaign from Haskell

Add the library and its matching test wrapper to the executable or test suite that runs the campaign.
The library exposes the module `Infector` alone, and its version bounds cover the exports of that module.

<!-- x-release-please-start-version -->
```cabal
build-depends: base, directory, filepath, infector ^>=0.1.0
build-tool-depends: infector:infector ^>=0.1.0
```
<!-- x-release-please-end -->

Run the program in the target Cabal project.
Cabal provides the build tool when you run the consumer with `cabal test`.
For an installed program, pass the installed CLI's path or add its directory to `PATH`.
The wrapper captures the test suites, and the caller receives their mutation counts.

`interpretProject` starts each command without a guard.
If `SIGKILL` ends the calling program, an active build or suite keeps running while the project's lock is free.
A caller that needs the cleanup runs `infector run` as a child process.

```haskell
import Infector (RunOptions(..), RunOutcome(CampaignCompleted), interpretProject, runCampaignWithWrapper)
import System.Directory (findExecutable)
import System.FilePath (searchPathSeparator)

main :: IO ()
main = do
  wrapper <- findExecutable "infector" >>= maybe (fail "Missing infector executable") pure
  let options = RunOptions Nothing Nothing Nothing Nothing []
  outcome <- interpretProject (runCampaignWithWrapper wrapper searchPathSeparator options)
  case outcome of
    Right (CampaignCompleted summary _) -> print summary
    failure -> fail (show failure)
```

Both `runCampaignWithWrapper` and `runCampaignWithProofs` accept the wrapper path, search path separator, and run options and use the CLI's automatic proof checks.
Pass `GroupDuplicates` to `runCampaignWithGrouping` to opt into representative measurements.
The latter returns the campaign outcome and a map from each selected mutant ID to its final status on completion.

To replay an ID from a report, add `text` to `build-depends` and pass the selected options to `runCampaignWithWrapper`.

```haskell
import Data.Text (Text)
import Infector (DigestRejection, RunOptions(..), parseMutantId)

selectMutation :: Text -> RunOptions -> Either DigestRejection RunOptions
selectMutation token options = do
  identifier <- parseMutantId token
  pure options{optionMutant = Just identifier}
```

<!-- x-release-please-start-version -->
To inspect the linked plugin, add `infector-plugin ^>=0.1.0` to `build-depends` and import `Infector.Plugin` qualified as `Plugin`.
<!-- x-release-please-end -->
Read its version with `Plugin.pluginVersion Plugin.identity`.
Read its build fingerprint with `Plugin.renderDigest (Plugin.pluginBuild Plugin.identity)`.

## Verify upstream suites

From the Infector checkout, run `mise run test:upstream` to fetch the pinned Parsec and containers commits over HTTPS with Git.
The task runs the public suites before checking each mutation and Infector's regression cases.
The checker uses QuickCheck replay seed `42` for plain builds, instrumented builds, and builds with a source patch.
On failure, the checker prints the path to the temporary workspace and keeps the test output.
Use the commands below to replay a single change in the corresponding repository.
For a failing QuickCheck property, inspect its counterexample in the reported output before starting another campaign.

## Replay the containers tests

```sh
# At the root of haskell/containers at 953428ad, run all suites against the selected library.
# set-properties detects the changed rank in lookupIndex.
infector run --mutate-package containers --mutant e5d9e7a1ce0d0fb8

# intset-properties detects the change in isProperSubsetOf on two empty sets.
infector run --mutate-package containers --mutant c00e12371d7dc3e6

# seq-properties detects a lost element when chunksOf splits a singleton sequence into chunks of size 2.
infector run --mutate-package containers --mutant d361c8b7cdfaabf2

# Changing the unsigned bound in splitAt splits [1,2] at index 2 into [1] and [2].
infector run --mutate-package containers --mutant acaa852ddd1fcc3f

# Changing takeWhile to dropWhile in Data.Tree.levels makes tree-properties time out.
infector run --mutate-package containers --mutant e36e5d1645d2d0a1

# Reading up to four levels gives [[1],[2,3],[4]] in the original and [[],[],[],[]] in the mutant.
ghc -ignore-dot-ghci -e 'import Data.Tree' -e 'take 4 (levels (Node (1 :: Int) [Node 2 [], Node 3 [Node 4 []]]))'

# Changing the second term of the bit queue's display range removes its high word.
infector run --mutate-package containers --mutant 1d4ccec3b765d736

# The public prop_bcc property detects a change from min to max in Data.Graph.bcc.
# The triangle test supplies the edges [(1,2),(2,1),(2,3),(3,2),(3,1),(1,3)].
# Its sorted components change from [[1,2,3]] to [[1,3],[2,3]].
TASTY_QUICKCHECK_REPLAY=42 infector run --mutate-package containers --mutant 702af28e0fcdce24

# No public suite reaches the addition in Data.Graph.indegree.
infector run --mutate-package containers --mutant 26ee2fcdf952ff6d

# Infector checks incoming edge counts [0,2,1,0] for edges [(0,1),(0,1),(1,2)] on vertices 0 through 3.
# graph-properties still finds the right vertex after changing the binary search midpoint.
infector run --mutate-package containers --mutant 42e88709453bf3ac

# Looking up the last of 1,023 keys takes 10 comparisons with div and 512 with mod.
```

## Parsec

```sh
# At the root of haskell/parsec at 6845fdd1, replay each change separately.
infector run --mutant 0af8b3a0b1adbef2  # No public suite reaches the character literal boundary.
infector run --mutant 9a3c62599530446c  # Quoted U+001A survives the public suites.
infector run --mutant 98f8c20725cac426  # Bug35 detects the subtraction in the numeric parser.
infector run --mutant 1c1c3c6d89fc01e7  # No public suite reaches the equality method for ParseError.
infector run --mutant 9c4242eb3f987805  # Compare the error positions with /=.
infector run --mutant 8cb7ef2505a2c3aa  # Compare the error messages with /=.
# Infector's equality test detects all three changes using errors with matching and differing positions and messages.
infector run --mutant 5aae69bc199c75b6  # No public suite reaches the tab stop calculation.
# After one letter and a tab, sourceColumn returns 9 with mod and 10 with div.
infector run --mutant 08849344d88d0305  # Make javaStyle match reserved words case-sensitively.
infector run --mutant f5101a1b8246d83e  # Make emptyDef match reserved words case-insensitively.
# The public suites reach neither setting.
# Infector checks how each parser handles "class", "CLASS", and "className".
```
