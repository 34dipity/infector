# Roadmap

This file lists the unbuilt work that the [architecture document](architecture.md) once described.
No code on `main` implements an entry of this file.
An entry with an open issue links that issue, and every other entry keeps the text of the architecture document.
The entries outside the sections "Operators" and "Command line" have no detailed design yet.

## Operators

`productCatalog` of `Infector.Ghc.Catalog` embeds eleven operators, and the design names twelve more.
The proposed default selection covers seven of the twelve.
`rounding-direction` swaps `floor` and `ceiling`, `enum-step` swaps `succ` and `pred`, and `parity` swaps `even` and `odd`.
`tuple-projection` swaps `fst` and `snd` when both components have the same type.
`integer-literal` turns `0` into `1`, `1` into `0`, and any other `n` into `n+1`.
A literal switches as a leaf, so `0` becomes `if g then 1 else 0`.
`negation-removal` turns `-x` into `x` through a rule of its own on the `NegApp` node.
The `negate` that it removes sits in a syntax operator and not in an occurrence node.
`statement-deletion` deletes a non-final body statement of a `do` block that GHC expands.
It never applies to a `do` block under `ApplicativeDo` or to a comprehension, because both keep their statements without `>>`.
It switches the generated `>>` occurrences of an expanded `do` block and takes each statement's span from the original statement.
The following fragment shows its switch in source notation for `s >> rest`, a non-final statement of an expanded `do` block.

```haskell
(if g then const id else (>>)) s rest
```

Five operators run on request alone, because they tend to produce equivalent mutants or change type inference in the patched source.
The opt-in set consists of `comparison-direction`, `condition-constant`, `string-literal`, `call-bypass`, and `operand-selection`.
Operand selection uses `const` and `id` at the head in the same way as statement deletion.
Static filters drop replacements that change nothing, such as mutating `x + 0`, negating the condition of an `if` with identical branches, or deleting `pure ()`.

## Source files

The plugin could decode a source file with bytes that aren't UTF-8 in its comments line by line instead of failing the whole module.
The text check needs the lines of the spans and no other line.

## Build integration

The plan includes support for stack projects.

## Execution engine

Optional adapters for tasty and hspec would select individual test cases through each framework's existing command-line arguments, using per-test-case reach records.
A suite without an adapter keeps suite-level runs.
Reuse of journaled runs across source changes would key each record by the hash of its mutable file instead of the whole `sources` input.
The first campaign's unit leaves one limit of the process to the supervisor's unit, without tests.
Infector doesn't handle its own start with one of its three standard descriptors closed, so a file that it opens could receive that number.
The supervisor's unit opens the null device at each closed standard descriptor at the start.

## Reports

The proposed GitHub report would write escaped GitHub Actions annotations with a limit on their number.
`--report github` would select that report.
The plan includes a static black-and-white HTML report.
A path that isn't valid Unicode needs its own encoding in the native report.

## Command line

`usageText` of `Infector.Core.CommandLine` lists the supported options, and the following synopsis holds the proposed additions.

```text
infector run [SCOPE...] [--suite NAME]... [--operators LIST]
             [--timeout-factor X] [--timeout-floor DUR]
             [--report github]
             [--builddir DIR] [--cabal-arg ARG]...
infector list [SCOPE...] ...
infector show ID [--patch]
```

A scope is a file, a directory, a module, or a package.
`--suite` narrows the suites, and `--operators` chooses the operators.
The plugin embeds every validated mutant of every operator, so the CLI would apply the operator selection at run time.
Issue [#54](https://github.com/34dipity/infector/issues/54) tracks `--timeout-factor` and `--timeout-floor`.
Each `--cabal-arg` value joins the one `cabal test` invocation of a campaign.
The values follow the arguments of infector in their own order.
The architecture document named `--builddir DIR` in its synopsis and gave the option no description.
`infector list` builds the instrumented tree and lists the mutants without running any test.
`infector show` prints a mutant's diff, status, reaching suites, captured output, and reproduce command.
The output that `--patch` adds to the default diff remains an open design point.

## Windows

The plan includes process supervision on Windows through job objects.
Windows support replaces the `unix` package, `/dev/null`, and `/dev/urandom` of the interpreter with the platform's own means.
On a platform whose variable names ignore case, such as Windows, a name that cabal spells in another case would look added.
The Windows work decides how the capture compares names.
The search for the unit that owns a file reads no Windows spelling of a path.

## Verification

The composed and removed channels with the real cabal stay with the zero-configuration unit, since that cabal changed no search path and removed nothing in the verifier's gate.
Testing on native Linux under a non-UTF-8 locale remains part of the platform work.
The [record on opaque processes](adr/run-test-suites-as-opaque-processes.md) names three more checks with the real cabal that have no confirmation yet.
They cover the spellings of a subdirectory and of a project with more than one package, the process groups, and the end of a grandchild.
A check of the dependency closure in cabal's plan would close what `ghc-free-components` leaves open, a dependency on `ghc` through another package.
The `warnings` gate misses a diagnostic header that the output of another job splits across lines, which a later change of the decision may close.
It also misses a header whose file touches text with a colon and no space between.
Reading the location from the right end of the word would close that case.
The hosted gate would check the commit messages of a range of commits.
The release gate would add a self-mutation campaign.
In that campaign, infector mutates its own code and runs its own test suite inside a container with a private PID namespace.
