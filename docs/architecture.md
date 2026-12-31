# Architecture

Infector instruments Haskell packages and runs their Cabal test suites to identify changes the tests miss.
`infector run` builds the bundled plugin, captures each suite's invocation, and checks the selected mutants for equivalence before deciding whether to start a suite.
The terminal identifies missed changes and prints their replay commands.
The native JSON report records each mutant's result and the campaign exit code.
The CLI can also write a Stryker report from the same campaign.
A journal of completed runs lets a later campaign take each run whose inputs still match instead of running it again.
The CLI can [run independent mutants in parallel](adr/run-independent-mutants-in-parallel.md).
The [roadmap](roadmap.md) lists the unbuilt work that this document once described, such as GitHub reports.
The design draws on the GHC 9.14.1 and cabal-install 3.16 sources and their official documentation.

Ten throwaway experiments outside the repository then tested that reading on 2026-11-30, on macOS arm64 with GHC 9.14.1 and cabal-install 3.16.1.0.
Experiment 1 dumped the typechecked syntax tree of eighteen small modules with `-ddump-tc-ast`.
Experiment 2 built a prototype plugin that switched `+` to `-` behind guards and validated each candidate.
Experiment 3 injected a do-nothing plugin through compiler flags into a Cabal project of three packages.
Experiment 4 captured the test environment of that project through `--test-wrapper`.
Experiment 5 ran GHC in-process with a prototype plugin installed as a static plugin, and it compiled, linked, and ran fixtures in that process.
Experiment 6 loaded a plugin package of three libraries into a cabal build of a separate project.
Experiment 7 computed a build fingerprint in a Template Haskell splice of such a plugin package.
Experiment 8 measured the source positions that GHC reports after tabs, characters outside ASCII, control characters, a byte order mark, a `LINE` pragma, and `CPP`.
Experiment 9 compared the source hash that GHC keeps for a module with the MD5 digest of the source file.
Experiment 10 stopped a cabal build from inside a plugin through three mechanisms.
Each measured result names its experiment in its own sentence or at the start of its paragraph or subsection.
A sentence that names the source reports a reading that no experiment has checked, and the remaining sentences state the design.
The final section lists the assumptions that remain unverified and gives each its fallback or the work that checks it.
Later work rewrites this document in place, and the records under `docs/adr/` explain the main decisions.

## Product contract

The user runs `infector` in the root of a Cabal project.
The tool finds the project and builds it once with instrumentation in an isolated build directory.
If any selected mutant needs measurement, two baseline runs establish which suites reached it.
The scheduler measures unproven mutants in fresh processes and classifies their outcomes.
It never edits a `.cabal` file or test code, adds no dependency, and reads no configuration file.
Any `exitcode-stdio-1.0` test suite works, whether it uses tasty, hspec, HUnit, QuickCheck, hedgehog, or a hand-written `main`.

The design work found two earlier implementations as of November 2026.
`sydtest-mutation-plugin` instruments the typechecked syntax tree and embeds all mutants in one build, but its license isn't open source.
`mutaskell` uses the copyleft `GPL`, evaluates a single module in an interpreter by default, and rebuilds per mutant in its `--exec` mode.
infector combines a permissive license, independence from test frameworks, an unmodified project, one build, and a checked soundness contract.

The soundness contract has three parts.
Neutrality means that the instrumented binary with no active mutant shows the same values, exceptions, and termination as the plain binary.
Fidelity means that the binary with mutant `k` active behaves like the source with exactly that mutant's textual patch applied and compiled normally.
The compile suite checks both on its fixture programs with the sweeps that the section on product verification describes.
Validity means that a candidate that doesn't type-check never reaches the build.
The plugin drops such a candidate inside the compiler with a recorded reason, so a candidate never breaks the user's build.

A campaign completes when every required baseline passes and every selected mutant has a terminal result.
Completion also requires that counters recomputed from the results equal the counters that the engine maintained along the way.

## Pipeline

One `infector run` command passes through a fixed sequence of stages, and each stage hands a concrete artifact to the next.
The command holds an exclusive lock on the project directory while using its `dist-infector` build directory.
In experiment 4, two concurrent cabal invocations on one build directory raced, one of them failed in `ghc-pkg`, and the race reset cabal's record of a unit.
That race shows that cabal doesn't lock a build directory itself, so infector can't treat its own lock as optional.
The command creates that directory with a `.gitignore` file containing `*`, and it writes nothing in the project outside that directory.

Discovery parses every local package's `.cabal` file and computes the set of mutable source files.
The CLI writes that set and the project root into a session file inside the build directory, and the plugin later reads it.
The session file is UTF-8 text whose first line is `infector-session 1` and whose second line is the canonical project root.
Each further line names one mutable file, and every path in the file is absolute and canonical.
The mutable files appear in ascending byte order without repetition, and every line ends with a line feed.
The CLI refuses a path that contains a line feed or a carriage return, because no line can hold it.
Every mutable file has a source path from the root, the project-relative path that the section on mutant identity defines.
The root itself thus can't be a mutable file, and neither can a file whose path from the root holds a backslash in a segment.
The session constructor in `protocol` and the session file's decoder both refuse such a file, so the plugin finds a mutable file's source path in one lookup.
The file's name is `session-<digest>.txt`, where the digest is the first eight bytes of the MD5 digest of the file's exact bytes in 16 lowercase hexadecimal digits.
Provisioning then makes sure that a build of the plugin exists for the user's compiler, using an immutable cache entry.

The build stage runs one `cabal test` invocation with compiler flags that load the plugin and with infector itself as the test wrapper.
GHC compiles every local module with the plugin, and the plugin writes one manifest per instrumented module next to its interface file.
Cabal then invokes the wrapper once per suite, and the wrapper records the suite's working directory and arguments without running it.
Of the environment, the wrapper records only what cabal changed: set values, search paths composed from inherited segments, and removed variables.
The CLI reads Cabal's `plan.json` and collects manifests from the active build outputs of local test suites and their dependencies.
Every mutable file of a built component needs a manifest.
The record [embed every mutant in one build](adr/embed-every-mutant-in-one-build.md) explains why one build carries every mutant.

Selection can narrow the manifest mutants by ID, by changed lines since a Git revision, or by both.
The campaign sets aside edits that every compilation excludes by an [ignore directive](#ignore-directives).
The extracted Rocq scheduler partitions the remaining selected IDs by their proof verdicts.
An empty measurement set completes without starting a suite.
Otherwise the baseline runs each suite twice on the instrumented binary with tracing on and no active mutant.
Both runs must pass, and the union of the guard files they leave behind gives each suite's reached set.

The scheduler runs each unproven mutant with the suites that reached it, one fresh process per run.
Each run sets `INFECTOR_ACTIVE` to the mutant id and `INFECTOR_TRACE` to a fresh directory, and the guard file in that directory witnesses activation.
Each campaign starts a fresh run, and it takes a journaled run whose inputs still match instead of running it again.
The report stage reads the final results and writes the terminal summary and the requested report files.

In the first campaign, `runCampaign` of `Infector.Core.RunCampaign` holds the whole of `infector run` as one pure program of requests.
`Infector.Core.CampaignProgram` defines that program: it finishes with its result, or it performs one request of the closed type `Step` and continues with the answer.
The result of `runCampaign` is a help request, a usage error, a campaign failure, or a completed campaign.
A completed campaign carries the terminal report and result counts, which `outcomeExit` uses to produce standard error and the exit status.
Each check that can fail is a named pure function of the core that gives its result or a campaign failure, and the program only threads those results.
The interpreter in the adapter answers each request and decides nothing, since every choice and the order of every step live in the program.
A request answers the failures that its documentation names, such as a file that the interpreter can't read, and the program decides on that answer.
Any other failure of input or output, of any request but `WriteProgress`, ends the run with the status 5 and the fixed line that `abortLine` gives for the request.
Every request has such a line.
`WriteProgress` writes lines to standard error and flushes them before the next request, and a standard error that can't take them drops them instead.
`Infector.Adapter.CampaignInterpreter` holds that interpreter: `perform` answers one request, and `interpret` performs a program's requests in order.
`interpret` stops at the first request that it can't answer, so no later request runs.
A fixed line never holds the text of the operating system's error, and an exception that's no failure of input or output escapes to the caller.
Four requests read the state of the process itself: the working directory, the environment, the executable's path, and cabal.
The working directory is the canonical path of the process's working directory.
The environment comes in the operating system's order, with every repeated name kept.
The executable's path is canonical and absolute, since it lands in `--test-wrapper`, and cabal's arguments must be identical between runs.
Cabal is the program `cabal` that infector's own search path names, run with exactly the request's arguments, environment, and working directory.
Its standard input is at its end from the start, so it never reads infector's own standard input.
Cabal gets infector's standard error itself for both of its output streams, and the interpreter relays nothing.
Cabal's bytes thus arrive in the order in which cabal wrote them, and before any line that infector writes after cabal ended.
An exception that interrupts the wait for cabal or a suite ends that process's group as an interruption does and reaps the process first, so no zombie remains.
The working directory and the executable's path come from the operating system, and the interpreter canonicalizes both.
The interpreter finds `cabal` on infector's own search path and makes the found path absolute, and a search path without `cabal` answers that cabal didn't start.
The found `cabal` is the first executable file of that name along `PATH`, and a directory of that name never counts.
An empty entry of `PATH` names infector's own working directory, and an unset `PATH` answers that cabal didn't start.
Cabal's two output streams get duplicates of infector's standard error, since a start closes the handles that it gets.
Cabal and every suite start through one shared helper, which gives the child `/dev/null` as its standard input and no descriptor of infector apart from its three standard streams.
Every child leads a process group of its own, and cabal a session of its own, as [Interruption](#interruption) describes.
Five helper commands answer other requests: `cabal path`, each `git` command, the build of the bundled plugin, `ghc --info`, and `ghc-pkg describe`.
The interpreter reads a helper's standard output through a pipe.
It decodes the output as UTF-8 in every locale and represents each invalid byte as a lone surrogate.
A second pipe takes the helper's standard error, and the interpreter keeps the last bytes of it.
After a failed helper's end, the interpreter reads what that pipe still holds until a read gives nothing.
A process outside the helper's group can keep the pipe filled, so those reads also stop a second on the supervisor's clock after their start.
When a helper ends with a status other than 0, `relayedError` cuts those bytes to the last 4096.
That end starts where a line starts, since the cut drops the rest of a line that it falls in.
Where the last line alone is longer than 4096 bytes, the end starts inside that line, at a character of UTF-8.
The interpreter writes that end to standard error before the request's own line, and a helper that ends with 0 adds nothing.
The compiler's read of an interface still gets `/dev/null` as its standard error, since a failed read answers the request.
The other requests act on the real file system and real processes.
One shared handler gives a request's fixed line for each `IOException` that the request didn't answer.
A regular file is what a status that follows symbolic links calls one, so a directory, a dangling link, and a loop of links never count.
A path leads to no entry when its check fails for a missing entry, a part of the path that's no directory, or a loop of links.
A directory that a request needs must open as a directory stream, so a missing path and any other entry there give the fixed line.
The directory of a report destination is the exception: the request takes its status, which must name a directory, and opens no stream there.
The removal of a run takes each entry's own status, follows no link, and never changes a permission.
An atomic write first removes the temporary file that an earlier write left, under the one name that `temporaryPath` gives in the target's directory.
It then creates that file with a plain file's permissions and without following a link there, renames it over the target, and removes it after a failed step.
Random bytes come from `/dev/urandom`.
A suite's standard input is `/dev/null`, and every failure before its process exists answers that the suite didn't start.
The interpreter depends on the package `unix` and on those two devices, so infector runs on POSIX systems alone.
The core also decides the end of a run, so the executable's `main` decides nothing.
`interpretedExit` takes the interpreter's result and gives a request's fixed line alone with the status 5, or an outcome's lines and status through `outcomeExit`.
`outputBytes` encodes each line in UTF-8 with one trailing line feed.
`unexpectedFailureExit` gives the fixed line `infector: unexpected failure` and the status 5 for a synchronous exception that escaped the interpreter, without any text of the exception.
`main` keeps the wrapper's mode first, which the environment decides before any argument counts.
Otherwise it gives `SIGCHLD` its default action and installs the handlers of the interrupting signals.
It then passes the arguments to `runCampaign` with the platform's search-path separator, and `interpretProjectWithin` runs the program under the handlers' supervisor.
After the output, `endWith` ends the process as `processEnd` of `Infector.Core.ExitStatus` decides.
That's the death by its signal for an interrupted campaign and for any run that recorded a signal, and the outcome's status otherwise.
Explicit help goes to standard output with exit status 0.
Campaign reports and diagnostics go to standard error.
The lines that a campaign writes while it runs go there too, before its report.
A synchronous exception that escapes ends the run through `unexpectedFailureExit`.
In the command-line mode, infector's exit status never depends on whether a write to its standard error works.
`main` drops a failed write of the lines, and the status stands.
The interpreter drops a failed write of the lines during a campaign in the same way, and the campaign goes on.
A broken standard error thus never turns a usage error or a failure into the status 1 of undetected mutants.
A broken pipe on standard error must not end infector by its signal either.
Infector never changes the disposition of the broken-pipe signal.
GHC's runtime catches that signal with a handler of its own, so a write into a pipe without a reader fails with an error instead of ending the process.
The start of a child resets a caught signal to its default, so the runtime's handler never reaches a child.
The whole runs show both halves.
A usage error into a pipe without a reader drops the failed final write and still ends with the status 64.
A campaign into such a pipe still writes its report and ends with its status.
The stand-ins of cabal and of a suite find the disposition that infector itself started with, as under plain `cabal test`.
These rules of standard error hold for the command-line mode alone.
In wrapper mode, a broken standard error stays one of the three known cases that end with another status.
By default the campaign runs one suite process at a time.
With `--jobs 2`, two independent mutants can run together, each with a separate deadline.

## Instrumentation

The package `infector-plugin` is a GHC compiler plugin, and GHC 9.14.1 is its first supported compiler.
The plugin embeds every validated mutant of every operator that the section [Operators](#operators) lists.

### Stage in the compiler

The plugin rewrites the typechecked syntax tree in `typeCheckResultAction`, which GHC runs after zonking and before desugaring.
In GHC 9.14.1, the rewritten bindings live in `tcg_binds`, which the source defines as a plain list, and GHC 9.10 defines as a bag.
GHC's own Haskell Program Coverage (HPC) instrumentation inserts its ticks into the same typechecked tree later, which sets the precedent.
The prototype plugin of experiment 2 rewrote `tcg_binds` in that hook, and its output compiled, linked, and ran.
Type information lets the plugin choose type-preserving replacements without affecting type inference of the original program.

Rewriting the renamed tree instead would let mutant branches take part in type inference, so one ill-typed candidate would fail the whole module.
A Core plugin would see only typed code but would lose exact source spans and the identity of source-level operators.
The record [instrument the typechecked syntax tree](adr/instrument-the-typechecked-syntax-tree.md) holds the full comparison.

### Switches at the function head

A switch never wraps a whole expression, so the rewritten code never duplicates an operand.
The plugin places the switch at the smallest function-valued piece of the mutation site.
For an operator or identifier swap, that piece is the located node of the occurrence itself, whatever syntax surrounds it.
The switch replaces that node with a parenthesis node at the occurrence's own location, and the parenthesis node holds a conditional on the guard.

```haskell
HsPar (HsIf (HsVar g) <mutant occurrence> (HsPar <original occurrence>))
```

Every new node below the outer parenthesis node carries a generated span, including the inner parenthesis node around the original occurrence.

In experiment 2, the mutant occurrence kept the original's wrapper of type and dictionary applications and changed only the identifier beneath it.
That one rule covered infix and prefix uses, both kinds of section, and the point-free use in `foldr (+) 0`.
The switch for `a + b` at `Int` desugared to the following Core expression.

```haskell
(case g of {False -> + @Int $fNumInt; True -> - @Int $fNumInt}) a b
```

In experiment 2, with the original occurrence placed directly in the conditional, HPC added one alternative box per site and changed the output of `hpc report`.
With the original occurrence under the generated-span parenthesis node, the coverage mix entries and the report matched the plain build exactly, which is why the design keeps that node.
A runtime switch can still change how often an optimized program records a tick.
GHC 9.14.1 merged the ticks for `eligible 17 18` and `eligible 19 18` when it simplified the ordinary build of `eligible age limit = age >= limit` at `-O1`.
The ordinary build recorded one execution of the comparison and the build with inactive switches recorded two.
Both runs reached the same source boxes.
A module that turns on the `Strict` extension also built and switched correctly.

Only the swap of `+` to `-` ran as a switch in the experiments.
`switchCondition` of `Infector.Ghc.Switch` builds the form for a condition negation, and `switchOccurrence` nests the guards of two mutants at one site.
The following fragment shows both forms in source notation.

```haskell
-- the condition c of an if expression or a guard
(if g then not else id) c

-- two mutants f1 and f2 of the same function f
if g1 then f1 else if g2 then f2 else f
```

Each operand appears exactly once, so evaluation order, sharing, and laziness stay as the source wrote them.
In experiment 2, an unused `undefined` operand stayed unevaluated with no active mutant, and a mutant that forced it crashed, which shows that the site was live.
The record [switch at the function head](adr/switch-at-the-function-head.md) explains why the whole-expression form loses.

### Guards and the environment protocol

Each mutant has one guard, a top-level binding of type `Bool` in the same module.
GHC never inlines a guard, and a guard takes no arguments, so a process evaluates it at most once.
Each instrumented module with accepted mutants gets one probe function that GHC never inlines.
Every guard passes the address of its hexadecimal id to the probe.

```haskell
$infector_g_<id> = $infector_probe "<id>"#
```

The probe decodes the id and calls `unsafePerformIO` around the environment and trace operations.
The optimized module contains one copy of the id decoder and the IO runner, including `noDuplicate#`.
Importing modules referred to a guard by name and never copied its body, even with `-fexpose-all-unfoldings`.
Inlining an instrumented function into another module worked at `-O1` and higher levels, and at `-O0` the interface carried no unfolding, so GHC inlined nothing.
After a fixture deleted a guard's trace file, 1,001 further uses of that guard in the same process didn't recreate the file.

The probe reads two environment variables, and for both an empty value counts as an absent variable.
`INFECTOR_ACTIVE=<id>` activates the mutant with that id for the whole process.
`INFECTOR_TRACE=<absolute directory>` makes a guard create an empty file named after its id in that directory.
With no active mutant, every guard that a run evaluates creates its file, and the files form the run's reached set.
With an active mutant, only the guard that becomes true creates its file, and that file is the activation witness.
An active id whose guard the run never evaluates, or that no guard has, leaves the directory empty.
With neither variable present, a guard evaluates to `False` without any effect.
In experiment 2, a baseline run left one file per evaluated guard and none for unevaluated code, and an active run left only the active guard's file.

A guard creates its file during its first evaluation, before it returns its value.
The witness thus precedes the mutant's effect, and a mutant that crashes the process still leaves its witness.
A guard that can't create its file raises from its evaluation, and the run fails.
A silent failure would show a reached mutant as unreached, and the run's failure makes the fault visible.

GHC permits one writing handle per file within a process.
When two units compile the same source, concurrent threads can force separate guards for the same id.
On a lock conflict, the probe checks that the marker path resolves to a regular file.
Other failures propagate to the suite.
In experiment 2, two threads forced 200 guards in opposite orders in 100 runs with `+RTS -N4`, and every run left exactly 200 files and no lock error.
The record [activate one mutant per process through the environment](adr/activate-one-mutant-per-process-through-the-environment.md) compares the other channels.

### Self-contained synthesis

The synthesized code refers only to entities of the `ghc-internal` package, and under GHC 9.10 and 9.12 also of `ghc-prim`, so user packages need no new dependency.
The probe uses `lookupEnv` from `GHC.Internal.System.Environment`, `unsafePerformIO` from `GHC.Internal.IO.Unsafe`, and `writeFile` from `GHC.Internal.System.IO`.
It uses `bindIO`, `thenIO`, `returnIO`, `eqString`, and `++` from `GHC.Internal.Base`.
`unpackCString#` decodes id literals and the two environment variable names.
GHC 9.14 defines it in `GHC.Internal.CString`, and GHC 9.10 and 9.12 define it in `GHC.CString` of `ghc-prim`.
`ghc-internal` also defines the wired-in constructors for `Maybe`, `Bool`, lists, the unit type, and `Char`, and the `IO` type constructor.
Under GHC 9.10 and 9.12, `ghc-prim` defines every one but `Maybe`.
The synthesis takes the wired-in names from GHC's own tables, so the same code serves every series.
In experiment 2, an instrumented module built with `-hide-all-packages -package base`, and its interface listed only `base` as a package dependency.
The module `Infector.Ghc.Switch` owns all synthesis, so a small runtime package or a per-module C stub can replace it without touching the traversal.
The record [synthesize guards without new dependencies](adr/synthesize-guards-without-new-dependencies.md) weighs those replacements.

Experiment 2 confirmed the way to add the guard bindings that the GHC 9.14.1 source suggests.
The plugin appends the bindings to `tcg_binds` as `VarBind` values.
It takes their names from `newGlobalBinder` and makes their identifiers with `mkLocalId` and `neverInlinePragma`.
It builds each right-hand side as Core with `GHC.Core.Make` and embeds that Core in the typechecked tree with the following expression.

```haskell
XExpr (WrapExpr (WpLet (EvBinds (unitBag (mkGivenEvBind v (EvExpr core))))) (HsVar v))
```

GHC 9.10 holds the wrapper and the expression together in the one field of `WrapExpr`, so `Infector.Ghc.Syntax` builds the node for each series.
Before it embeds a right-hand side, the plugin runs `lintExpr` on it once, with the Core's free variables in scope.
A right-hand side that Lint rejects is an absorbed failure, so the module compiles unchanged and its manifest records `internal-error` with the binding's name and Lint's errors.
Without that check, a probe built with a wrong type for `lookupEnv` reached the desugared module, and only a build with `-dcore-lint` refused it.
Lint accepts consistent Core of any type, so the plugin then requires `eqType` to hold between `exprType` of the right-hand side and `idType` of its binder.
A right-hand side of another type is an absorbed failure too, and the detail of the manifest names the binding and gives both types.
Without that comparison, a probe built with `String` as the result of `unsafePerformIO` passed Lint, and a build with `-dcore-lint` failed after desugaring beside a manifest that said `instrumented`.
The plugin builds each guard from its own probe and `Bool`, so the probe is the one binding whose Core type an imported entity can change.

In experiment 2, the guards and the probe passed `-dcore-lint`, `-dstg-lint`, and `-dcmm-lint` at `-O0`, `-O1`, and `-O1 -fexpose-all-unfoldings`, and the program linked and ran, so the synthesis needs no fallback.
The instrumented modules also passed `-fwrite-ide-info -fvalidate-ide-info` with valid scopes and no round-trip errors.

Adding the bindings later in a Core pass doesn't work.
The source shows that Core Lint runs right after desugaring.
It rejects free local identifiers and refuses global identifiers as binders.

### Candidate validation

For the original fragment `F` and each replacement `F_k`, the plugin desugars both alone with `initDsTc` and `dsLExpr`.
It runs Core Lint on each result with `lintExpr`.
The Lint configuration comes from `initLintConfig` applied to the fragment's free variables, which `exprFreeVarsList` returns, so those variables are in scope during Lint.
In experiment 2, Lint with an empty variable list rejected every valid original fragment.
The plugin turns off the fixed-representation check `lf_check_fixed_rep`, as GHC's own post-desugar pass does.
It then requires `eqType` to hold between the two Core types.
The plugin wraps every step in `try`, and a diagnostic or an exception at any step rejects the candidate with a recorded reason.
Comparing types with `hsWrapperType` alone isn't enough, because the source shows that it ignores dictionary arguments.
A displaced occurrence gets its own rejection, and an occurrence of the same id in its place still switches.
Two occurrences of one mutant id that both stand in their place have the same offsets in the buffer that GHC lexed.
By the position rule, they thus come from one written occurrence that the tree holds twice, and they share one guard.

Experiment 2 showed that each check catches what the other misses.
Replacing `+` with `/` or `==` with `<` failed Lint through a dictionary mismatch while `eqType` held.
Replacing `+` with `negate` failed `eqType` while Lint passed, and replacing `+` with `-` passed both.
An ill-typed occurrence embedded without validation failed compilation under `-dcore-lint`, but without that flag it compiled, linked, and ran.
Validation is cheap: 10,000 validations took 36 to 38 ms with one `initDsTc` per fragment, and 18 to 19 ms with one `initDsTc` for the whole batch.

The plugin validates a candidate after every other check of the decision.
Each fragment is the occurrence alone with its wrapper, so the replacement receives the original's type arguments and dictionaries.
A desugaring that reports a diagnostic gives `desugar-diagnostic`, a Lint that reports errors gives `core-lint`, and Core types that differ give `type-mismatch`.
Each such entry holds the operator as its original text and the replacement's text, with an empty detail, so no name that the compiler generated reaches the manifest.
A step that throws gives `validation-exception`, so a compiler panic stays apart from a rejection that validation decided.
Its detail names the step and holds the exception's text, which can name what the compiler generated.
The steps are the preprocessing of the replacement, the desugaring of the original, the desugaring of the replacement, the Lint, and the comparison of the Core types.
With `-Widentities`, the desugarer panicked in `applyTypeToArgs` on `fromIntegral` in place of `+`, and that candidate gets `validation-exception`.
A rejected candidate leaves the module to compile unchanged at that occurrence, and its id activates nothing.
Test catalogs pin `type-mismatch` with `negate` and `core-lint` with `/` in place of `+`, at `Int`, at `Double`, and at a polymorphic type with a dictionary.
The record [validate each candidate before embedding](adr/validate-each-candidate-before-embedding.md) gives the reasons.

### Patch contract

Every mutant carries its source span and its replacement text, and the report diff and the differential test oracle both use that same data.
Experiment 1 showed that an occurrence span includes the parentheses of a prefix use such as `(+)`, the backticks of an infix identifier, and a module qualifier.
A mutant's span is that whole occurrence span, and the mutant id covers it.
The replacement text reproduces the occurrence's adornment, so backticks, prefix parentheses, and a module qualifier stay as the source wrote them.
Only the name inside changes, so `P.+` becomes `P.-` and `(+)` becomes `(-)`.

Before accepting a candidate, the plugin runs seven checks in a fixed order, and the first one that fails decides.
It checks that the span names the module's own file and that the source text at the span equals the expected occurrence, adornment included.
It checks that the occurrence stands at that span.
The patch edits the source file at the span while the switch sits at the occurrence, so the two must be one place.
The text check also filters code that comes from `deriving` clauses and splices.
The place check rejects an occurrence that a line pragma reported at another occurrence of the same text, and preprocessed occurrences without a verified correspondence to the source.
It then rejects a replacement whose text would read as something other than an operator there, such as the minus sign of a right section or a negation.
Next, the replacement's spelling must resolve in the module's top-level scope to exactly the intended name.
For an unqualified replacement, the plugin also checks local bindings inside the enclosing declaration.
Last, the validation that the section on candidate validation describes must pass.
When the two operators share a fixity, the patch replaces the text of the whole occurrence span.
A Boolean connective can change fixity without changing how its operands group.
The plugin accepts the single-token edit when grouping holds and rejects a changed or ambiguous parse with the detail `fixity`.
The [Boolean replacement decision](adr/accept-boolean-replacements-that-preserve-operator-grouping.md) describes the comparison.

### Exclusions

The plugin skips compiler-generated code, with one exception for match groups that `do` expansion generates, because those contain user code.
The generated `>>` occurrences of an expanded `do` block stay unswitched, because the renamed source holds no use with their name and span.
The plugin skips Template Haskell quotes and all code that splices and quasi-quotes produce.
The typechecked tree carries no marker for splice output, and GHC gives every node of that output the span of the expression that the splice ran.
The plugin records that span in `spliceRunAction`, which GHC calls once for each expression splice, declaration splice, and quasi-quote.
GHC also calls that action for the expression of an `ANN` pragma, which applies `toAnnotationWrapper`.
Such a run generates no code, so the plugin keeps no span for it, and a module with annotations and no splice lists no `splice` region.
It keeps the spans in the module's Template Haskell state, `tcg_th_state`, and skips every node whose span lies inside one of them.
The outermost node of a typed splice's output starts at the splice's dollar signs, two columns before the expression.
The plugin thus widens each span by two columns to the left.
A written form around a whole splice stays a candidate, so `condition-negation` applies `not` to a splice in the condition of a written `if`.
In experiment 5, the prototype instrumented a `+` that a splice produced, at the splice's own span, so the exclusion is necessary.
Before the exclusion, three conditions inside splice output became mutants whose patches named the splice's span, and four plus signs there got `span-text-mismatch`.
It also skips arrow notation, static forms, and primitives without bindings.
Each splice, quote, static form, and `proc` expression gives one skipped region with the reason `splice`, `quote`, `static`, or `arrow`.
A `do` block that reaches the plugin without GHC's expansion, such as one under `ApplicativeDo`, gives a skipped region with the reason `applicative-do`.
The plugin lists a skipped region only when its span stands in the module's own source file.
The traversal enters the operand of a negation and the body of an expression pragma such as `SCC`, so an operator below either one is a candidate.
It leaves a module unchanged and writes no manifest for it when the module's canonical source path isn't in the session's mutable set.
Such modules include `hs-boot` files, signatures, modules that only a test suite compiles, and every autogenerated module.
The plugin instruments exactly the modules whose canonical source path is in the session's mutable set, and an autogenerated module is never in that set.
In experiment 3, the autogenerated `Paths_*` modules of test suites reached the plugin.

The traversal has no wildcard case, and it skips any constructor it doesn't recognize, so unknown syntax stays uninstrumented.

### Scope of the arithmetic switch

The plugin's first rewriting work embeds one operator, `arithmetic-operator`, with the variants `plus-to-minus` and `minus-to-plus`.
A candidate is an occurrence of `+` or `-` whose resolved name is the class method of `Num` from `GHC.Internal.Num`, so an operator that a module defines with the same spelling is never one.
Unary negation `-x` holds no occurrence of `-`, as the section on typechecked shapes shows.
The traversal visits guards, right-hand sides, and local declarations in function and pattern bindings.
It retains the pattern on the left of each binding.
A local function binding that GHC doesn't generalise arrives without an abstraction, and the traversal enters it too.
Under `MonoLocalBinds`, a local function that uses a variable of its enclosing function is such a binding.
It enters function applications, infix applications, list and tuple elements, parentheses, and both kinds of operator section.
It also visits `if` and `let` expressions, lambda bodies, and the scrutinee and alternatives of `case` expressions.
The traversal visits the supplied arguments of boxed and unboxed [tuple sections](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/tuple_sections.html).
It visits the first term, the optional second term, and the optional end of an [arithmetic sequence](https://www.haskell.org/onlinereport/haskell2010/haskellch3.html#x8-400003.10).
The selected `Enum` method determines which terms the program evaluates.
With `OverloadedLists`, the sequence retains the result type's `fromList` conversion.
The plugin visits the result expression, generator sources, local declarations, and guards of a [list comprehension](https://www.haskell.org/onlinereport/haskell2010/haskellch3.html#x8-420003.11).
It visits every branch of a [parallel comprehension](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/docs/users_guide/exts/parallel_list_comprehensions.rst).
In a [transform qualifier](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/docs/users_guide/exts/generalised_list_comprehensions.rst), it visits the preceding qualifiers, the optional key, and the function supplied to `then` or `using`.
The plugin keeps the operations GHC selects for sequencing, guards, and parallel branches under [`MonadComprehensions`](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/docs/users_guide/exts/monad_comprehensions.rst).
GHC 9.14 keeps `\case` in the constructor of a plain lambda, so the traversal treats its alternatives like those of other lambdas.
Under `LexicalNegation`, `(- 1)` is a right section of `-`, and the plugin switches its operator, because the patched `(+ 1)` is a section too.
It enters the operand of a negation and the body of an expression pragma.
It skips every other form without descending into it.
The traversal visits a compound expression inside any of GHC's [type and evidence wrappers](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/Tc/Types/Evidence.hs#L139-L186).
It rebuilds the wrapper around the same expression, keeping casts, type variables, and class dictionaries in scope.
It also visits the term inside an [expression type signature](https://www.haskell.org/onlinereport/haskell2010/haskellch3.html#x8-560003.16) and keeps the annotated type.
An identifier retains its type and evidence wrappers during validation and switching.
In `(P.sum @[]) @Integer`, the plugin validates the fold at `[Integer] -> Integer` and edits only `P.sum`.
The patch and mutant ID use the span of the [written name](adr/switch-instantiated-functions-at-the-written-name.md).
A [visible type argument](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/type_applications.html) can follow a term argument, as in `keep (n + 1) @Bool`.
The traversal visits `n + 1` and retains the written `@Bool`.
For example, [`runST`](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/libraries/ghc-internal/src/GHC/Internal/ST.hs#L128-L133) accepts a computation polymorphic in its state thread.
An update such as `modifySTRef' ref (\n -> n + 1)` has a mutation site at `+`.
A comparison inside a [higher-rank callback](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/rank_polymorphism.html) uses the caller's `Ord` dictionary on each invocation.
The traversal follows written class defaults and instance methods through GHC's type and dictionary abstractions.
GHC-generated method bodies have no mutation sites.
The traversal visits the expression matched by a [pattern guard](https://www.haskell.org/onlinereport/haskell2010/haskellch3.html#x8-460003.13) and retains the pattern.
A named function in a `let` guard keeps its enclosing declaration path, as it does in a `where` clause.
The plugin visits the guards and results of a [multi-way conditional](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/docs/users_guide/exts/multiway_if.rst) in source order.
Inside an ordinary `do` block, the plugin follows statement expansions and switches an identifier only when its resolved name and span also occur in the renamed source.
The same check selects written elements from GHC's expansion of an [overloaded list](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/overloaded_lists.html).
A `rec` statement of an ordinary `do` block reaches the traversal through that expansion, so an operator inside the statement is a candidate.
The traversal enters no expansion of an `mdo` block, so it skips the whole block.
The traversal enters GHC's expansion of an expression only when the written form is an ordinary `do` block, a list, a record update, an infix use, or a section.
It skips every other expansion, such as the expansion of a field selection under [`OverloadedRecordDot`](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/overloaded_record_dot.html).
The traversal keeps the patterns of a match as GHC gives them, so it skips the expression of a [view pattern](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/view_patterns.html).
The traversal also skips a function binding whose name GHC derived, such as the builder of a pattern synonym, whose `where` clause the user wrote.
An occurrence in a skipped form is neither a mutant nor a rejected candidate.
The manifest lists a skipped form as a skipped region when the form is a splice, a quote, a static form, arrow notation, or an unexpanded `do` block.
The other skipped forms appear nowhere in the manifest.
Among them are an unboxed sum, an implicit parameter binding, an `mdo` block, a binding whose name GHC derived, a field selection, and the expression of a view pattern.

The plugin reads the module's source file again as the section on source positions describes.
A file that it can't read again, whose digest differs from the source hash, or that isn't UTF-8 is an absorbed failure.
The module then compiles unchanged with an `internal-error` manifest.
For a decorated name, the plugin uses GHC's lexer to locate the variable and preserves its qualifier, punctuation, whitespace, and comments.
The [source spelling decision](adr/retain-the-source-spelling-of-mutated-names.md) describes the patch and its identity.
A span without the expected variable token gets `span-text-mismatch` with the source text and no replacement.

A candidate that passes the text check must also stand in its place.
For a plain module, the start and end of the occurrence must match the original code point offsets after removal of a leading byte order mark.
For a module using the C preprocessor, the plugin follows its line markers to find the source file, line, and token offsets in GHC's buffer.
The plugin decodes octal escapes in a line marker to find the UTF-8 source path and its adjacent include files.
It looks up the span using [GHC's filename spelling](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/Parser/Lexer.x#L2075-L2099) and retains the [preprocessor's quoted spelling](https://gcc.gnu.org/onlinedocs/cpp/Preprocessor-Output.html) for the second pass.
It matches the token and its adjacent characters, then runs the module's preprocessor on a temporary copy with the replacement.
The output must match the expected edit, including the locations of the other emitted lines.
A mismatch gives `span-text-mismatch` and records the failed position or replacement check.
A preprocessor that runs on the edited copy and exits with a failure refuses the edit, which counts as a mismatch of the replacement.
A replay that throws otherwise, such as a preprocessor that no longer starts, gives `validation-exception` with the exception's text.
Only the original preprocessing pass writes warnings and errors to the compiler log.
The [preprocessing decision](adr/verify-patches-through-the-c-preprocessor.md) describes the cost.

For a literate Haskell module, GHC's `unlit` extracts the code before the optional C preprocessing pass.
The plugin reads the source filename and line number from the resulting markers.
It replays the edited file through the same phases and compares the output at the original source location.
In bird notation, `unlit` replaces the leading `>` with a space, so an operator in column two still has a unique source position.
The terminal diff retains the bird track from the written file.
The [literate Haskell decision](adr/verify-edits-in-literate-haskell.md) describes the acceptance rule.

The plugin resolves the file that a span names from GHC's working directory and takes its real path.
A span belongs to the module's own file when that path equals the module's canonical source path, whatever spelling the span holds.
Every other span names another file.
A candidate whose span names another file gets `other-file` with an empty original text and no replacement.
Its detail is the file's name as GHC's span holds it, such as `other.hs`.
A candidate whose span lies in the module's own file but covers no text gets `span-text-mismatch` with an empty original text, no replacement, and an empty detail.
A `LINE` pragma that names the module's own file can put a span beyond the file's end, where it covers no text, or on other text.
In GHC 9.14.1, the path that such a span holds keeps the pragma's spelling, a leading `./` included.
GHC's diagnostics and its dump of the parsed syntax tree print that path without the leading `./`, so only the span itself shows the spelling.
The replacement's text must read as an operator at the occurrence, or the candidate gets `replacement-reads-differently` with the original text and the replacement.
Without `LexicalNegation`, the plus sign of a right section such as `(+ 1)` gets the detail `section`, since the patched `(- 1)` would be a negative number and not a section.
Under `LexicalNegation`, `(- 1)` is a right section, so the negation rule alone judges a right section there.
The negation rule applies to a replacement whose text is `-`, and it gives the detail `negation`.
The module's lexer reads the replacement with the characters before and after the sign in the compiler input.
An infix minus preserves subtraction in `a-1` and in a left section followed by a comment.
A prefix minus or a negative literal gives the detail `negation`.
The decision record [Lex the replacement minus in context](adr/lex-the-replacement-minus-in-context.md) describes the check.

The written replacement must resolve to the catalog name through its original import qualifier or through unqualified scope.
A candidate that fails gets `replacement-not-in-scope` with the operator as its original text and the replacement's text as its replacement.
Its detail is empty when no entity has the spelling.
Otherwise it names the modules that define the entities found, in ascending order and joined by a comma and a space, such as `GHC.Internal.Num, Ops`.
An explicit import list, a re-export of another module, and another module's operator imported qualified alone leave the method as the one entity.
Variable lookup uses the names available at the written qualification.
A record field's selector thus counts where the module has it as a function, whether the module declares the field or imports it, and a field under `NoFieldSelectors` doesn't.
For an unqualified replacement, the plugin checks local names in the term namespace of the enclosing top-level declaration.
In `forall mod. Integral mod => mod -> mod -> mod`, the type variable permits the edit from `div @mod` to `mod @mod`.
For a [required type argument](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/required_type_arguments.html), the plugin reads the pattern's namespace before GHC erases it.
The parameter in `f mod x y` shadows the function `mod`, while the explicit type pattern in `f (type mod) x y` leaves the function in scope.
The rule is conservative on purpose, so a binding counts also where its scope doesn't cover the candidate.
A binding in a form that the traversal doesn't enter counts as well, and so does one that a record wildcard makes.
Only local names count, since a use of an entity of the module binds nothing.
A top-level declaration is one element of GHC's typechecked bindings, so declarations that call each other without type signatures count as one.
A binding of one of them thus rejects a candidate of another, an over-rejection that the rule accepts.
A candidate that fails gets `replacement-shadowed` with the same original text and replacement and an empty detail.

A candidate that passes those checks goes through the validation that the section on candidate validation describes.
Desugaring that fails gives `desugar-diagnostic`, Lint that fails gives `core-lint`, and Core types that differ give `type-mismatch`.
Each entry holds the operator as its original text and the replacement's text, with an empty detail.

The plugin checks the span's file first, then the text at the span, and the place.
The reading follows, the right section before the negation, and then the replacement's scope, the declaration's bindings, and the validation last.
The first check that fails decides.

The plugin switches each accepted occurrence at the occurrence itself, and the manifest lists its mutant with the declaration path and one occurrence.
Its guards read `INFECTOR_ACTIVE` and `INFECTOR_TRACE` as the section on guards and the environment protocol describes.
The plugin takes its operators as a catalog, so a test can embed variants that the product doesn't, such as those that validation rejects.

That work leaves seven limits unpinned on purpose.
No fixture reaches `desugar-diagnostic`, so no test pins that branch of the validation.
A module summary without the buffer that GHC lexed counts as preprocessed, and no fixture yields such a summary.
By the position rule, accepted occurrences that share one key come from one written occurrence that the tree holds twice.
They share one guard and one manifest entry that counts them, and no fixture yields such a key yet.
The literate fixtures check bird tracks, LaTeX code blocks, and a replacement that a macro rewrites.
No fixture yields an occurrence without a span in the lexed buffer, so no test pins its rejection as `displaced`.
No test evaluates one guard for the first time from two threads at once, and that case rests on experiment 2 with the prototype plugin.
One source file compiled in two units gives two guards with one id in one process.
If two threads force both guards for the first time at once, their files could collide on GHC's lock of file handles, and no test pins that case either.
A later unit decides whether a guard creates its file without that lock, with a fixture that reproduces the collision.

### Failures inside the plugin

The plugin stops the compilation when it can't read its instructions or write its record.
Three failures do so: an option count other than one, a session file that the plugin can't read or decode, and a manifest that it can't write.
They concern infector's own files, and without the session file the plugin can't know which modules are mutable.
A silent fallback would make such a failure look like a project without mutants.
The plugin raises the error while the module compiles, and the error message starts with `infector:` and names the file.
The plugin checks its options and reads the session file before it decides whether a module is mutable, so those two failures stop every module.
A manifest write can fail only for a mutable module, because the plugin writes no manifest for a module outside the mutable set.

The plugin absorbs every failure while it inspects or rewrites a mutable module.
The module then compiles unchanged, and its manifest records the status `internal-error` with the rendered exception as its `detail`.
Candidate validation stays separate, because a failure there rejects only that candidate with a recorded reason.

Experiment 10 compared three ways to fail a cabal build from inside a plugin.
`throwGhcExceptionIO (ProgramError msg)` in `typeCheckResultAction` printed `<no location info>: error:` followed by the message once per module that compiled, and the build exited with status 1.
`failWithTc (mkTcRnUnknownMessage (mkPlainError [] (text msg)))` printed the message at `src/A.hs:1:1` with a source excerpt.
`throwGhcExceptionIO (CmdLineError msg)` in `driverPlugin` printed `<command line>: <msg>` once, before any `Compiling` line.
Under cabal, a fresh build runs a C compiler probe with the user's `ghc-options`, which loads the plugin, so a failure in `driverPlugin` appeared in cabal's configure step.
`throwGhcExceptionIO` and the `GhcException` constructors come from `GHC.Utils.Panic`.
The design raises the error while a module compiles, and a further early check in `driverPlugin` remains a later refinement.

### Typechecked shapes

In GHC 9.14.1, experiment 1 measured the following shapes.
Every top-level binding with a signature arrives as an `AbsBinds` node around one `FunBind`, whose match group holds the matches and their guarded right-hand sides.

```haskell
XHsBindsLR (AbsBinds [] [] [ABE poly mono wrap prags] [TcEvBinds] [FunBind ...] True)
MG (MatchGroupTc ... FromSource) [Match FunRhs pats (GRHSs (GRHS [guards] body :| []) EmptyLocalBinds)]
```

An occurrence of a class method arrives as a `WrapExpr` node whose wrapper applies the type and then the dictionary.
The dictionary is a local evidence variable such as `$dNum`, never the global instance.

```haskell
XExpr (WrapExpr (WpCompose (WpEvApp (EvExpr (Var $dNum))) (WpTyApp t)) (HsVar (L span id)))
```

A method with type variables of its own, such as `foldr`, `>>`, `>>=`, or `return`, carries two nested `WrapExpr` nodes.
A polymorphic function that isn't a method, such as `fst`, has one `WrapExpr` that applies only a type.
A monomorphic function such as `not` or `&&` arrives as a bare `HsVar`.

In `div @Int`, GHC stores the checked type in `HsAppType` and applies the `Integral Int` dictionary in an enclosing `WrapExpr`.
The replacement receives both arguments in order.

An infix operator expression keeps the renamed original beside an expansion that applies the operator occurrence to the operands.

```haskell
ExpandedThingTc (OrigExpr (OpApp (Fixity 6 InfixL) a op b))
  (HsApp (L generated (HsApp (L opSpan <wrapped +>) a)) b)
```

The operator occurrence carries the span of its token.
That span includes both backticks in ``a `div` b`` and the whole qualified token in `a P.+ b`, whose renamed side keeps the user's qualifier.
A right section expands through a generated `rightSection` head that takes the operator occurrence as an argument, and a left section expands to the operator occurrence applied to its one operand.

```haskell
-- (+ 1)
ExpandedThingTc (OrigExpr (SectionR op lit)) (HsApp (HsApp <generated rightSection> <wrapped +>) lit)
-- (1 +)
ExpandedThingTc (OrigExpr (SectionL lit op)) (HsApp <wrapped +> lit)
```

Prefix and point-free uses such as `(+) a b` and `foldr (+) 0` arrive as a plain `HsApp` spine without an expansion.
The span of such an occurrence includes its parentheses, and no `HsPar` node appears.
Applications of identifiers such as `min a b`, `fst p`, `not c`, and `subtract 1` also arrive as a plain `HsApp` spine.

Negation `-x` arrives as a `NegApp` node, which holds `negate` in its syntax operator with a generated span, so no operator occurrence exists.

```haskell
NegApp x (SyntaxExprTc <wrapped negate with a generated span> ...)
```

An `if` expression arrives as `HsIf c x y`.
A guard arrives as a `BodyStmt` of type `Bool` with the condition's span, and `otherwise` arrives as a `BodyStmt` over `HsVar otherwise`.

```haskell
GRHS [BodyStmt Bool <cond> NoSyntaxExprTc NoSyntaxExprTc] body
```

A literal arrives as `HsOverLit`, and its witness takes at least three shapes.
A literal of known type has the short-cut witness `HsLit (HsInt ...)`.
A literal used as an operand, even at `Int`, and a polymorphic literal apply `fromInteger` to a type, a dictionary, and an `HsInteger` literal.
A string literal has `HsString` as its witness, either directly or through `fromString`.

```haskell
HsOverLit (OverLit (OverLitTc False (HsLit (HsInt ...)) Int) (HsIntegral ...))
fromInteger @t $dNum (HsLit (XLit (HsInteger ...)))
fromString @s $d (HsLit (HsString ...))
```

An overloaded literal needs both its `ol_val` and its witness updated.

A `do` block without `ApplicativeDo` arrives as an `ExpandedThingTc (OrigExpr (HsDo ...))`, and every statement is its own `ExpandedThingTc (OrigStmt ...)`.
A body statement `s` becomes the first argument of `>>`, and a bind uses `>>=` with a generated lambda whose origin is `Generated (DoExpansion (DoExpr Nothing)) DoPmc`.

```haskell
HsApp (HsApp <wrapped (>>)> s) rest
```

The `>>` and `>>=` occurrences carry generated spans and two nested `WrapExpr` nodes, so a statement's span and identity come from the original statement kept beside the expansion.
A `do` block with `ApplicativeDo` stays an `HsDo` with an `ApplicativeStmt` and contains no `>>`.
A list comprehension also stays an `HsDo`, and its filter is a `BodyStmt` that carries the filter's span.

The desugarer and the coverage pass both use the expanded side, so the plugin rewrites the expanded side too.
A shape that differs from these never becomes a candidate, and the manifest records `expansion-shape-unrecognized`.

### Mutant identity

A mutant id is 16 lowercase hexadecimal digits, the first eight bytes of the MD5 digest that `GHC.Fingerprint` computes over a byte string.
The byte string is the netstring encoding of nine fields in a fixed order.
The fields are the project-relative source path with `/` separators, the start line, the start column, the end line, and the end column.
The operator id, the variant, the original text, and the replacement text follow.
Lines and columns count from 1, and the end column lies one past the last character.
Each field is UTF-8 text, and each number is its decimal digits.
A netstring is the decimal length of a field in bytes, a colon, those bytes, and a comma, so no two lists of fields share an encoding.
`fingerprintString` hashes four bytes for each character, so it computes a different digest.
The id uses the path instead of the package and module, so a source file that a library and a test suite both compile yields the same ids in both.

The plugin identifies a module by its canonical path, the real path of GHC's working directory joined with `ml_hs_file`, and it never uses `ms_hspp_file`.
Experiment 3 showed that GHC's working directory is the package directory, that `workingDirectory` in `DynFlags` is `Nothing`, and that `ml_hs_file` is relative to that directory for source modules.
In experiments 2 and 3, `ms_hspp_file` named a temporary file for a module that uses `CPP`, and in experiment 2 it otherwise held the spelling relative to the working directory.
The plugin normalizes the file names in source spans the same way, and the project-relative path in the digest is relative to the canonical project root.
For a local package outside the project root, that path climbs with one `..` segment for each directory of the root that the file isn't below.

### Manifest

The plugin writes one JSON manifest for each module whose canonical source path is in the session's mutable set, and for no other module.
The manifest lies next to the module's interface file, at the interface path `ml_hi_file` with `.infector.json` appended, such as `Foo.hi.infector.json`.
The plugin writes each manifest atomically and orders every collection deterministically.
A manifest records its schema number, the plugin's version and build fingerprint, the session digest, the unit, the module, the source path, and the source hash.
The build fingerprint is the digest of the plugin package's own sources, which the plugin computes while it compiles, and the section on package layout defines it.
The source hash, `source.hash` in the manifest, is the first eight bytes of `ms_hs_hash`, the fingerprint that GHC keeps for the module's source.
Experiment 9 showed that `ms_hs_hash` is the MD5 digest of the original source file's bytes, including a byte order mark, also for a module that uses `CPP`.
In that experiment, the first word of the fingerprint in 16 lowercase hexadecimal digits equaled the first 16 digits that `md5` printed for the file.
The source hash thus equals the digest of the source file's exact bytes.
The manifest writes the build fingerprint and the source hash as 16 lowercase hexadecimal digits each, like a mutant id.

Manifest format 3 records the numbered switch positions for each proof region in `proofs`.
GHC assigns positions starting at one for each mutant when it inserts the guards.
The adapter projects the original source and specializes every guard for one ID together in the rewritten expression.
The inactive projection must match the original.
The checker requires the positions across successful regions to cover the complete range exactly once.
The CLI checks the source hash, the session, the bundled compiler adapter's fingerprint, and GHC's interface dependency on the complete manifest before using the inputs.
Each GHC interface for the source must attest a verified manifest, including interfaces from other compilation ways.
A compiled copy without a matching manifest sends its source to measurement.
Formats 1 and 2 still supply measurement candidates.
Format 2 records only occurrence counts.
Format 4 adds guarded paths, multivariate arithmetic, and pairs of independent edits.
Format 5 adds `ignore-directives` in source order and retains `proofs` when present.
Each directive carries its comment's `span`, its `reason` and the ascending IDs in `mutants`.
An empty array of IDs preserves a directive that matched no edit.
Without directives, the manifest keeps its earlier format.

Boolean terms preserve the result and the sequence of first demands on up to eight local variables.
Branch terms combine Boolean predicates with opaque result expressions identified by their branch paths.
A changed opaque result receives a distinct label, so both versions must reach the same unchanged leaf or stop on the same predicate.
Guarded paths follow ordered clauses, `if`, `case compare`, and short-circuit predicates over standard `Int`, `Word`, `Char`, and `Integer` values.
Boolean predicates, opaque branches, and guarded comparisons share the [reachable decision checker](adr/check-equivalence-over-reachable-decisions.md).
Each decision records the operands it demands and partitions the remaining values of an input according to the test.
The checker advances both expressions under the same restrictions and follows any remaining decisions after one expression reaches a leaf.
A repeated comparison can distinguish values left open by an earlier test of the same affine form.
The search treats distinct affine forms as independent, so it can visit paths that no integer input follows.
Each branch inherits the order of first demands from its prefix, which avoids rebuilding the trace at each leaf.
At each reachable pair of leaves, the checker compares both the results and the accumulated order.
Comparing opaque branch labels at the leaves removes a separate search for each possible label.
Rocq proves that the three checkers agree with their exhaustive or label-by-label references.
A new predicate reuses the search by supplying its decision tree and proving that the translation preserves its demand trace and result.
Integer terms use standard addition and subtraction on constants and up to eight local `Integer` variables.
The adapter checks GHC's dictionary bindings and literal conversions.
The checker compares first demands and affine coefficients and tests whether the greatest common divisor of the coefficients divides the constant difference.
Format 4 records the two specializations of a condition and the switch positions for each ID.
Each consuming interface attests its compilation flags and dependencies before the CLI accepts a certificate involving rewrite rules.
The CLI reads the usage entries of each interface once per campaign and checks that they contain both dependency fingerprints.
Reusing the entries requires the same compiler, interface path, and fingerprint of the complete interface file.
Each term has at most 64 nodes, and the absolute value of each integer literal fits in 256 bits.
Rocq checks the semantics of the projected terms, the partition of selected IDs, and the choice of representatives.
The proof check names the theorems that the kernel rests on.
It requires the sources to print the assumptions of exactly those theorems, in that order, and Rocq to print one closed context for each.
A count of closed contexts alone accepted sources that audited one theorem twice in place of another.
The projection of GHC's syntax onto terms lies outside the proofs, so property tests compare it with a reference evaluator.
One property generates pairs of Boolean terms and expects the checker to certify a pair exactly when the evaluator gives both terms the same outcome for every assignment.
An assignment gives each input true, false, or a failure that names the input.
Another property writes programs of Boolean functions from generated terms and compiles them with the plugin.
It expects each projected term in the Boolean notation to be the term of a function or of a subterm.
It also expects each certified mutant to print the lines that the evaluator gives for the original terms.
Three more properties generate pairs of scalar terms, of integer terms, and of guard paths, each with a reference evaluator over the integers.
An assignment of those gives each input an integer or a failure that names the input.
The checker is to certify two scalar terms exactly when the evaluator gives both the same result for every assignment.
The integer checker and the guard path checker refuse some equal pairs, so their properties expect no certified pair that the evaluator separates.
They expect the evaluator's answer for two numbers, for two comparisons of the same operands, and for two paths whose conditions all relate the same two inputs.
Both properties require pairs with a negative literal and pairs that differ in the boundary of one relation alone.
The guard path property also requires pairs that the evaluator separates by the place of an end alone, where both paths reach ends of the same mark.
A further property writes programs of integer calculations, scalar numbers, and guard paths from generated terms and compiles them with the plugin.
Eleven functions of each program have a mutant that the checker certifies, and the manifest is to hold the notation of each whole function.
Those eleven hold a negation, a match on the truth values, guards that end at `otherwise` in a function and in a multi-way `if`, and arguments of `Int`, `Word`, and `Char`.
One of them takes a `Bool` beside two arguments that both have type `Integer`, `Int`, `Word`, or `Char`.
Four more functions come from the generators without such a promise: a comparison, a number, a path that ends at conditions, and a path that ends at sums.
The property expects each projected term to be a reading of a part of one function, and each certified mutant to print the lines of the evaluators.
The plugin proves a mutant of a path beyond 64 tokens in the branch notation, which the property passes over and a separate case pins.
It also runs both mutants of each pair proof and expects the same lines from both.
Fixed cases pin the forms that the projection refuses, and each case compares all certified terms with an exact list and holds a mutant that the plugin does certify.
No proof reads a single guarded alternative, a pattern guard, a `let` guard, or a call of `id` that the source holds.
None reads a negation over `Int` or `Word`, or a sum or a difference over `Int`, `Word`, or a `Char` with an instance of `Num` in the program.
None reads a literal of `Int` or `Word` at 2 to the power 256, a term with nine names, or an integer term of 65 tokens.
A proof also keeps the failure of a last guard apart from the result `False`.
No written program gives a proof the literal node `HsInt`.
GHC builds that node in derived code, in the bindings of type representations, in the witness of an overloaded literal, and as the length for `fromListN`.
Derived code compares such a node with an `Int`, but the plugin passes over the bindings that GHC generates.
A copy of the sources whose checker read the strict relation of a guard path as the inclusive one failed the guard path property.
A copy that read `l` of an integer comparison as the strict relation failed the integer property.
A copy whose projection wrote a tested end, or a changed end, as a kept end failed the program property.
A copy that ignored a pattern guard certified a mutant that prints other lines, and it failed the case of that form.
The same happened to a copy that read machine arithmetic as that of the integers and to one that gave a ninth name the slot of another.
Tests compare the parallel schedule with the serial model across every completion order of small generated campaigns.
The proof relies on the GHC adapter to match the typed source, the installed guards, and the selected instance dictionaries.
The [switch coverage decision](adr/check-every-switch-before-skipping-tests.md) extends the [Boolean equivalence decision](adr/prove-boolean-equivalence-before-running-a-mutant.md).

The project compiler reads each binary interface with `readBinIface`, the same reader that [GHC uses for `--show-iface`](https://github.com/ghc/ghc/blob/ghc-9.14.2-release/compiler/GHC/Iface/Load.hs#L1107-L1114).
The CLI passes a fixed expression to `ghc -e` and supplies the interface path in the child process's `INFECTOR_INTERFACE` variable.
The expression returns the source fingerprint and a list of path and fingerprint pairs from `UsageFile` records.
GHC 9.10 and 9.12 store both fields directly, and GHC 9.14 makes them optional.
Haskell's `show` preserves quotes and line feeds in a path by escaping them.
A manifest or rule witness counts only when one record matches its canonical path and full fingerprint.
The [decision to read binary interfaces](adr/read-file-dependencies-from-binary-interfaces.md) explains why the displayed text can't establish that match.

The function `readInterfaceUsage` in `Infector.Core.InterfaceUsage` decodes one complete response.
Each fingerprint has 32 lowercase hexadecimal digits, and the first 16 digits of the source fingerprint form the source digest.
A failed query or a malformed response gives no evidence.

The supervisor reads the full response while it waits for the compiler's exit status.
If another process holds the output pipe open after the compiler exits, an interruption still ends the read.
An interruption during the read leaves the cache unchanged.

The responses in `infector/fixtures/interface-usage` cover all three supported GHC series.
A plugin registers `witness.txt` and a second file whose path includes quotes and a line feed for the module `Registered`.
The module `Forged` has rule names that resemble file entries and no file dependencies.
Run the commands below from the repository root on macOS with arm64 to regenerate the responses in a fresh directory.
The fixture paths include the absolute directory name.

```sh
set -eu
query=$(mise x -- ghc -ignore-dot-ghci -package-env - -XGHC2021 -e 'putStr interfaceQuery' infector/src/Infector/Adapter/InterfaceQuery.hs)
mkdir -m 700 /tmp/infector-interface-usage
cp infector/fixtures/interface-usage/*.hs infector/fixtures/interface-usage/witness.txt /tmp/infector-interface-usage/
cd /tmp/infector-interface-usage
cp Helper.hs "$(printf 'a "quoted"\npath.txt')"
for v in 9.10.3 9.12.4 9.14.2; do
  mkdir -p build-$v
  mise x ghc@ref:$v -- ghc -dynamic -shared -fPIC -package ghc -this-unit-id witness-plugin \
    -outputdir build-$v/plugin -o build-$v/libwitness-plugin.dylib WitnessPlugin.hs
  mise x ghc@ref:$v -- ghc --make -no-link -O1 -outputdir build-$v/registered \
    "-fplugin-library=$PWD/build-$v/libwitness-plugin.dylib;witness-plugin;WitnessPlugin;"'["/tmp/infector-interface-usage/witness.txt","/tmp/infector-interface-usage/a \"quoted\"\npath.txt"]' \
    Registered.hs
  mise x ghc@ref:$v -- ghc -c -O1 -outputdir build-$v/forged Forged.hs
  for module in Registered Forged; do
    name=$(printf '%s' "$module" | tr '[:upper:]' '[:lower:]')
    INFECTOR_INTERFACE="$PWD/build-$v/$name/$module.hi" mise x ghc@ref:$v -- ghc \
      -ignore-dot-ghci -package-env - -no-user-package-db -hide-all-packages -package base -package ghc \
      -e "$query" > "$name-ghc-$v.txt"
  done
done
```

A mutable module ends with the status `instrumented` or `internal-error`.
The manifest of an instrumented module lists `mutants`, `rejected`, and `skipped-regions`.
After an internal error, the manifest carries the rendered exception as its `detail` and no collection.
Experiment 6 showed that `ml_hi_file` is relative to the package directory when the build directory lies inside the package directory, and absolute when it lies outside.
A relative interface path starts at GHC's working directory, the package directory, so the manifest lands beside the interface file in both cases.
The CLI never relies on a manifest path that the plugin reported.
It searches the `build` directory inside each local test dependency's `dist-dir`, including the test units themselves.
When a cached library registration points elsewhere, Cabal registers the selected library again before linking the suites.
The [build output decision](adr/read-manifests-from-active-cabal-build-outputs.md) describes the profile switch that requires both checks.

During its own compilation, the plugin computes its build fingerprint from its sources, and that fingerprint together with the plugin's version is the plugin's identity.
The campaign key takes the plugin identity from the manifests.
Manifests of one campaign that disagree about it are an infrastructure error, whose diagnostic names mixed instrumentation as the cause and the build directory to remove.

Each element of `mutants` gives the mutant's id, operator, variant, span as lines and columns, original text, replacement text, declaration path, and occurrence count.
The declaration path names the declarations from the top-level binding down to the innermost one that encloses the mutant.
A [written method](adr/identify-method-bodies-from-renamed-declarations.md) has a class or instance head before its name, as in `["instance Eq ParseError", "=="]`.
A [pattern binding](adr/group-pattern-binders-in-declaration-paths.md) shares one path component across its term binders, such as `most, end` in `chunksOf`.
An unnamed local pattern binding inherits the enclosing path.
Each element of `rejected` gives the candidate's operator, variant, span, original text, optional replacement text, reason code, and detail.
The reason codes are `replacement-not-in-scope`, `replacement-shadowed`, `type-mismatch`, `core-lint`, `desugar-diagnostic`, `inside-splice`, and `other-file`.
They continue with `span-text-mismatch`, `literal-witness-unrecognized`, `replacement-reads-differently`, `no-binding-id`, `partial-occurrence`, and `expansion-shape-unrecognized`.
The last two are `pattern-match-coverage` and `validation-exception`.
Each element of `skipped-regions` gives a span and one of the reasons `splice`, `quote`, `static`, `arrow`, `generated`, and `applicative-do`.
A new code keeps the schema number, and a reader built before the code refuses a manifest that carries it at its third step.
Every key of a manifest uses kebab-case, like the keys of the native report.

The CLI reads a manifest with `decodeManifest` from its module `Infector.Core.ManifestFile`.
That reader accepts exactly the bytes that `encodeManifest` writes for some manifest and returns that manifest, so the encoder's output alone defines a valid manifest.
The collections keep the order of the bytes, which is the encoder's order.
The reader checks other bytes in four steps and reports the first step that they fail.
First, the bytes must be one JSON value in UTF-8.
Second, the value must be an object whose `schema` member is 1, 2, 3, 4, or 5.
A failure there keeps the number found, so a manifest of another format version gets a diagnostic of its own.
Third, each member that the encoder writes for the manifest's status must be present, have its JSON type, and hold a value that `protocol` accepts.
A failure there names the member by its path of keys and array indices.
Last, the bytes must equal the encoder's bytes for the manifest read.
That one comparison refuses an unknown member, another order of members or elements, other whitespace or number notation, and a mutant id that differs from the derived one.
Its failure gives the offset of the first byte where the two differ.

A manifest carries lines and columns only and no text offsets.
Every consumer that needs text offsets maps lines and columns through the one column mapping in `protocol`, which the section on source positions defines.
Those consumers are the plugin's span-text check, the report diff, and the differential oracle.
That mapping lives in the module `Infector.Protocol.SourceText`.

### Source positions

The column mapping follows the positions that GHC reports.
Experiment 8 measured them in GHC 9.14.1 and found that they agree with `advance_tabstop` in `GHC.Types.SrcLoc`.
Lines and columns start at 1, and each code point advances the column by one, also outside the Basic Multilingual Plane.
A tab at column `c` moves to column `((c - 1) div 8 + 1) * 8 + 1`.
A carriage return, a form feed, and a vertical tab each count as one column and never start a line, and only a line feed starts a line.
A UTF-8 byte order mark at the start of the file isn't counted, and the end column lies one past the token.

In `protocol`, `sourceText` decodes a source file's bytes as UTF-8 without a leading byte order mark and refuses bytes that aren't UTF-8.
`spanText` gives the text that a span covers, with the line feeds between its lines.
Every code point has a position, the line feed that ends a line included, and so does the end of the file.
A file that ends with a line feed thus has one more line, whose only position is the end of the file.
A dump of the parsed syntax tree of experiment 8's files reported such a position, line 7 and column 1, for a file of six lines.
A span covers no text when one of its positions belongs to no code point and isn't the end of the file.
A column inside a tab's expansion is such a position.
`sourceText` prepares the text for lookups by line, so finding a span's text doesn't scan the whole file.

In experiment 8, with `\t` standing for a tab, the `+` in `t1 a b = a\t+ b` had the reported column 17 at code-point column 12.
The `+` in `\ta + b` had column 11 at code-point column 4, and the two plus signs in `t6 a b = a +\tb + a` had columns 12 and 19 at code-point columns 12 and 16.
The `+` in `m3 𝑥 = 𝑥 + 1` had column 10 by both counts.
With `\f`, `\v`, and `\r` standing for a form feed, a vertical tab, and a carriage return, the `+` in `g1 a b = a\f+ b` had column 12 by both counts.
The same held with `\v` or a lone `\r` in place of `\f`.
On line 1 of a file that starts with a byte order mark, a `+` at code point 59 after the mark had column 59.

The plugin reads the module's source file again at its canonical path and checks that the digest of its bytes equals the source hash.
It maps spans on that text, and it reads the preprocessed buffer `ms_hspp_buf` only to compare it with that text.
Experiment 8 found that `ms_hspp_buf` holds the file's bytes without a byte order mark when `CPP` is off, and the preprocessor's output when `CPP` is on.
A source file that the plugin can't read again, or whose digest differs from the source hash, is a failure while the plugin inspects the module.
A source file that isn't UTF-8 is such a failure as well.
The module then compiles unchanged, and its manifest records the status `internal-error`.
A probe compiled a module with the byte 0xFF in a line comment and one with the byte 0xFE in a block comment.
GHC 9.14.1 accepted both without a diagnostic, also with `-Wall`.

Experiment 8 also found two cases where a position doesn't refer to the original file.
After `{-# LINE 100 "other.hs" #-}`, a span named `other.hs` and line 101.
Under `CPP`, line numbers stayed those of the original file, but a column after a macro that changes the line's width referred to the preprocessed text.
Code inside a removed `#if 0` block yielded no site.

The plugin rejects a candidate whose span names another file as `other-file`.
Under `CPP`, the plugin maps a written occurrence to the compiler buffer and preprocesses its source patch to verify the replacement.
The compile suite runs that rejection for a module that expands a macro before a plus sign and for one in which nothing expands.

### Recompilation

GHC asks a plugin for a recompilation fingerprint through `pluginRecompile`, and the source shows that this hook receives no module.
The plugin returns `MaybeRecompile` with one fingerprint over its option string and its own build fingerprint, because a per-module answer isn't possible.
It takes exactly one option, the path of the session file, and never depends on option order.
The session file contains only stable data, the project root and the mutable files, and never the selection.
Changing a selection leaves the session unchanged.
Editing a directive changes the source and follows normal recompilation.

Experiment 3 measured how cabal and GHC decide to recompile.
An identical second `cabal test` printed `Up to date` and never started GHC, so GHC never consulted `pluginRecompile`.
With the default answer `impurePlugin`, every module of every component that cabal rebuilt recompiled, and test-suite modules compiled twice per build.
With `MaybeRecompile`, only the edited module recompiled, and its dependents relinked.
Changing only the `-fplugin-opt` value reconfigured every local unit and recompiled every module, while touching the file that the option names left cabal at `Up to date`.

For that reason the session file has a content-addressed path, and its name carries the digest of its content.
A changed mutable set changes that path and with it the compiler flags, so cabal reconfigures and rebuilds every local module with the new set.

The compile suite's recompilation tests observe GHC's side in two in-process sessions over one output directory and unit id at `-O0`.
With the same sources and session file, the later session type-checks no module, and every manifest keeps its bytes and modification time.
A session file that names another mutable set makes it type-check every module and write every manifest under the new session.
An edit that keeps one module's interface makes it type-check that module alone.
That module's manifest then shows the new source hash and mutant, and every other manifest keeps its bytes.
Another build of the plugin with the same session file makes the later session type-check every module.
In an export, a plugin whose answer forced recompilation failed the unchanged and the edited case, and a fingerprint without the option failed the case of another mutable set.
A plugin that left an existing manifest in place failed the case of another mutable set and the edited case on their manifests.
A fingerprint without the build digest failed the case of another build.
No test claims that a later session removes the manifest of a module that left the mutable set.
The CLI ignores such a manifest, because its session digest isn't the session's.

### Package layout

The package `infector-plugin` lives at `infector/plugin` inside the `infector` package directory, so the source distribution of `infector` can embed it.
It has three libraries.
The internal library `protocol` holds pure code: id derivation, patch rendering, column and offset mapping with GHC's tab rule, the digest of the build fingerprint, and the manifest encoder.
The manifest encoder writes its bytes with the JSON writer in `Infector.Protocol.Json`, which every JSON file of the protocol shares.
It also encodes and decodes the session file.
It depends only on GHC boot packages.

The internal library `ghc-api` is the only library that depends on the `ghc` library, and it also depends on `ghc-boot` for the names of the language extensions.
It holds the traversal in `Infector.Ghc.Ast`, the synthesis in `Infector.Ghc.Switch`, the decision in `Infector.Ghc.CandidateDecision`, and the catalog in `Infector.Ghc.Catalog`.
A catalog names each operator and identifies the original and replacement names by defining module, spelling, and namespace.
The closed type `OperatorFamily` of the library `protocol` holds every operator of the built-in catalog, and `familyName` gives the id of each one.
The plugin looks for conditions to negate when a catalog holds an entry of the family `ConditionNegation`.
The built-in catalog records the Prelude binding for each pair.
The `extremum` operator resolves its three pairs through the `Ord`, `Foldable`, and `Bounded` classes.
Each replacement keeps the type arguments and dictionaries of the original occurrence.
The plugin [checks every distinct replacement](adr/validate-all-replacements-at-a-source-occurrence.md) for a written name and nests the accepted guards at the function head.
Repeating a catalog entry counts the source occurrence once.
The two comparison families use the `Eq` and `Ord` methods from the occurrence's dictionary.
For example, `x < y` can become `x <= y` or `x >= y`.
With a `Double` NaN operand, all three comparisons return `False`.
A method's name is also its text in the source and in a manifest.
The `ghc-api` library exports `mkPlugin` for a single catalog and `mkCatalogPlugin` for a list of catalogs.
Compiler tests pass their own catalog to `mkPlugin`.
The `ghc-api` library resolves names with `lookupOrig` and `tcLookupId`.
The `integral-division` family resolves the `Integral` methods in `GHC.Internal.Real` and swaps `div` with `mod` and `quot` with `rem`.
The GHCi examples use a negative dividend to show how each pair rounds the quotient.
For a dividend of −7 and a divisor of 3, `divMod` returns `(-3,2)` and `quotRem` returns `(-2,-1)` under the [Haskell 2010 Report](https://www.haskell.org/onlinereport/haskell2010/haskellch6.html).
The prototype of experiment 2 resolved `+`, `-`, `negate`, `/`, `==`, and `<` this way.

The `ghc-api` library builds with GHC 9.10, 9.12, and 9.14 from one tree, as the record [share compiler-facing modules across GHC series](adr/share-compiler-facing-modules-across-ghc-series.md) decides.
The directory `ghc-api/shared` holds every module that all three series compile unchanged.
A module that differs has one copy of each distinct text, in a directory named for the series that compile it.
Conditionals on the compiler's version in the package description select the directories.
No module uses conditional compilation.
The one variant module, `Infector.Ghc.Syntax`, differs in each series, so `ghc-api/ghc-9.10`, `ghc-api/ghc-9.12`, and `ghc-api/ghc-9.14` each hold a copy.
It reads GHC's expressions and statements into the forms of `Infector.Ghc.ExpressionForm`, which the traversal in `Infector.Ghc.Ast` matches.
A form names what a node is and holds the children that the traversal can enter, and no variant states what the traversal does with a node.
Two declarations of `Infector.Ghc.ExpressionForm` decide that for all three series.
For a shape around one expression, `treatment` enters the expression, passes over the node, or lists the node as a skipped region with a reason.
For a shape without a child, `omission` passes over the node or lists it with a reason, and its type leaves no way to enter the node.
Each variant names every constructor of GHC's expression and statement types, and the traversal names every form, so a constructor that a later GHC adds stops the compilation.
Under GHC 9.10, the extension constructor of a typechecked statement has a strict field without values.
GHC 9.10 reports an alternative for that constructor as redundant, so the variant for GHC 9.10 leaves the constructor out.
The variant also reads and builds the parts that the series spell differently.
These parts are a case alternative, an integer literal, the guarded alternatives of a right-hand side, and a renamed name.
They also include a wrapped expression, a fixity, the imported modules, a module's bindings, and an equation's patterns.
Another series takes one more variant directory beside these and passes the same suites.

The public library defines `plugin` by applying `mkModulePlugin` to `productCatalog` and the plugin identity.
The product catalog also pairs the two named constructors of a monomorphic enumeration in its defining module.
Each replacement preserves the written qualifier and passes the same scope and type checks as a Boolean constructor.
The identity contains the package version and the plugin's build fingerprint.
The public library computes the build fingerprint with a Template Haskell splice.
The `ghc-api` library re-exports the `Plugin` type, so the public library can define `plugin` without a direct dependency on `ghc`.
The splice sits in the public library because cabal rebuilds that library after any of its dependencies changes, so every change to the package's sources changes the digest.
In experiment 7, a splice in `ghc-api` kept a stale digest after an edit to the public library.
With the splice in the public library, an edit to `protocol`, to `ghc-api`, or to the public library each changed the digest.
In the same experiment, the public library defined `plugin` through `mkPlugin` from the internal library without `ghc` in its `build-depends`.
In experiment 6, a user build loaded the three libraries through `-package-db`, `-plugin-package-id`, `-fplugin`, and `-fplugin-trustworthy` without any further flag.
On macOS, GHC loaded the shared libraries of the internal libraries by their absolute paths in that experiment.

The build fingerprint is a 64-bit digest, the first eight bytes of an MD5 digest like a mutant id.
Its input covers the package description file and every `.hs` and `.inc` file below the directories `src`, `protocol`, and `ghc-api`, whether a stanza lists the file or not.
The input holds two netstrings per file: the file's path relative to the package directory, and then the file's exact bytes.
The files appear in ascending order of those paths.
A pure function in `protocol` computes the digest from the list of paths and contents, and the splice only finds and reads the files.
The splice reads each file by its relative path from GHC's working directory, and it registers every file with `addDependentFile` under its absolute path.

Experiment 7 measured such a splice under cabal.
GHC's working directory during a cabal build was the package directory, also when a parent project listed the package as a subdirectory.
Two builds with different build directories gave the same digest.
After a change to a listed file, GHC recompiled the splice's module, but only when cabal started GHC for that component.
On its own, cabal never noticed a file that no stanza lists, and the splice picked up such a file only at the next rebuild of the public library.
Cabal compiled each module once with `-dynamic-too`, so the splice ran once per clean build, and the static and dynamic objects carried the same digest.
The splice added about 5 to 15 ms of compile time.

The package `infector` contains a public library, the private library `internal`, and the `infector` executable.
The private library keeps decisions that depend only on values under `Infector.Core`.
It keeps effects on files, clocks, the environment, and processes under `Infector.Adapter`.
The CLI never links the `ghc` library, so one executable serves every supported GHC version.
The manifest and the session file carry format numbers, and the tests of the plugin and the CLI share the same golden files.
Those golden files live in `infector/plugin/fixtures/contract/`.
The private library `internal` of `infector` compiles `infector/plugin/protocol` alongside the campaign modules.
It exposes `Infector.Protocol.BooleanKernel` to the unit suite so the tests can check the size limit on both inputs to a proof.
The two packages share one implementation of the digest, mutation ID, session file, and source positions.
The public library of `infector` [exposes the module `Infector` alone](adr/expose-one-module-as-the-campaign-library.md), which reexports the protocol types in campaign signatures.
The CLI never depends on the package `infector-plugin`.
The manifest reader lives in the CLI, because it uses a JSON library that the plugin can't depend on.
Round-trip properties with the shared encoder and the golden manifest keep that reader compatible with the plugin.
The central modules and fixtures sit at the following paths.

```text
infector/plugin/ghc-api/shared/Infector/Ghc/Ast.hs
infector/plugin/ghc-api/shared/Infector/Ghc/Switch.hs
infector/plugin/ghc-api/shared/Infector/Ghc/CandidateDecision.hs
infector/plugin/ghc-api/ghc-9.14/Infector/Ghc/Syntax.hs
infector/src/Infector/Core/ParallelPhase.hs
infector/src/Infector/Adapter/CampaignInterpreter.hs
infector/src/Infector/Adapter/Supervisor.hs
infector/fixtures/e2e/plain/
```

Fixture projects live under the `fixtures` directory of their package and never under a `test` directory, so the source targets of the repository gates never contain them.

The record [support one compiler release behind a compatibility library](adr/support-one-compiler-release-behind-a-compatibility-library.md) explains the single-series start, and the record on [shared compiler-facing modules](adr/share-compiler-facing-modules-across-ghc-series.md) refines it for a second series.
The CLI [resolves the plugin library with the project compiler](adr/resolve-the-plugin-library-with-the-project-compiler.md) so the CLI and project can use different supported patch releases.

### Operators

Each operator has a stable kebab-case id that names the property it changes.
`productCatalog` of `Infector.Ghc.Catalog` holds the eleven operators that the product's plugin embeds.
`arithmetic-operator` swaps `+` and `-`, and `integral-division` swaps `div` with `mod` and `quot` with `rem`.
`comparison-boundary` swaps `<` with `<=` and `>` with `>=`, and `comparison-negation` swaps `<` with `>=`, `>` with `<=`, and `==` with `/=`.
`boolean-connective` swaps `&&` and `||`, and `boolean-constant` swaps `True` and `False`.
The plugin recognizes standard `Bool` constructor expressions in record construction and record updates.
Field puns, wildcard fields, and constructor patterns keep their original spelling.
The replacement must be available in the [data constructor namespace](adr/resolve-boolean-constructors-in-the-data-namespace.md).
The plugin reports `pattern-match-coverage` for Boolean inputs to guards and case expressions because GHC can use their known values to establish exhaustiveness.
For example, the coverage check accepts `case True of True -> 1` when incomplete patterns are errors.
`condition-negation` applies Prelude's `not` to a standard `if` condition, a Boolean guard, a list comprehension filter, or an operand of Prelude's `&&` or `||`.
The plugin uses an imported qualifier when a local binding hides `not`.
It accepts a guard when a later unconditional alternative in the same group preserves coverage.
The switch applies the chosen function to one occurrence of the condition, preserving the original evaluation order and short-circuiting.
The [condition negation decision](adr/negate-conditions-at-the-function-head.md) describes the source edit and the check for `Bool`.

`extremum` swaps `min` with `max`, `minimum` with `maximum`, and `minBound` with `maxBound`.
`fold-monoid` swaps `sum` with `product`, `and` with `or`, and `all` with `any`.
`list-slice` swaps `take` with `drop` and `takeWhile` with `dropWhile`.
`enumeration-constructor` swaps the two named constructors of a monomorphic enumeration in its defining module.

An identifier swap applies at any occurrence of a catalog name, including sections and point-free uses.
[Candidate validation](#candidate-validation) compares the Core types of the original and the replacement and has the final word.

## Build integration

The CLI package `infector` drives cabal-install 3.16 from release 3.16.1.0 and every release of cabal-install 3.18.
The definition `servedToolchains` of `Infector.Core.Toolchain` lists those releases beside the GHC series 9.10, 9.12, and 9.14.
Statements here about Cabal's behavior come from the cabal-install 3.16 source and documentation, except where a sentence names an experiment.
Experiments 3 and 4 ran cabal-install 3.16.1.0 on a project of three local packages.
One package used the Custom build type, and another had C sources, data files, and a dependency from the store.
The record [drive the user build with compiler flags alone](adr/drive-the-user-build-with-compiler-flags-alone.md) summarizes the choice.

### Cabal project discovery

For an explicit `cabal.project`, `cabal test all:tests --dry-run` resolves the test targets and supplies the local package directories in `plan.json`.
The instrumented build captures each suite's working directory, arguments, and environment.
`Infector.Core.Campaign` and `Infector.Core.Workspace` hold its decisions as pure functions.
For an implicit project, the working directory must contain one package description with a name ending in `.cabal` and starting with a character other than a dot.
A probe of cabal-install 3.16.1.0 found no package in a root with only `.cabal` or only `.layout.cabal`.
Beside `dotpkg.cabal`, a file named `.cabal` changed nothing, and cabal built `dotpkg` alone, so a name that starts with a dot never counts.
An implicit project must declare a test suite.
An explicit project can place its library and test suites in separate packages.
`dist-infector` gets a `.gitignore` that holds `*` and a line feed.
The session file goes below `dist-infector/infector/sessions`, and each run gets a fresh directory below `dist-infector/infector/runs`, named by its run id.
The program removes the directories of earlier runs, which are the other entries of `runs` named by 16 lowercase hexadecimal digits.
At its start, it removes those that no journaled record names, and once its measurement completes, those that no kept record names.
A run's directory holds the capture directory, a trace directory for each suite's baseline, and the trace and output files of each mutant run.
The capture files stay there until a later run removes the whole directory.
An early design note had the raw capture files deleted after reading, and the capture file now holds only cabal's changes, so that note no longer applies.
The first baseline writes `baseline/<number>.stdout` and `baseline/<number>.stderr`.
The second baseline uses the same layout under `repeat/`.
They sit beside the baseline's trace directory and never inside it, since every name in a trace directory counts as a traced mutant.
The suites there have numbers from 1 in the ascending order of their ids.

`Infector.Core.Pipeline` holds the decisions that the adapter of `infector run` would otherwise make on its own.
It reads the changed lines from the hunk headers of a patch and the commit from the output of `git rev-parse`.
A file that `git ls-files` lists as untracked has a change on every line.
A hunk header with a negative count or a number beyond `Int` fails the request for the changed lines.
It reads the compiler from the answer of `cabal path`, and the library directory and the version from the settings of `ghc --info`.
For one operating system, it names the candidate files of the plugin's shared library from the registration that `ghc-pkg describe` prints.
It selects the plugin's unit from the plan of the bundled plugin's build.
The adapter starts each process, checks its exit status, and tests which candidate file exists.
The one cabal request comes from the run options, the project root, the session digest, and the path of the infector executable.
The workspace supplies the build directory and session file.
The bundled plugin supplies the package database and unit ID by default, and the executable serves as the test wrapper.
The request passes `--project-dir=.` as its one extra argument.
The capture directory is fresh, and only wrappers write there.
A capture's name is 16 lowercase hexadecimal digits and `.json`.
A failure marker's name is the same digits and `.failure`, or the fixed name `missing-suite-executable.failure`.
Any other name in that directory fails the campaign on its own, a wrapper's leftover temporary file included.

After the one `cabal test` invocation, a failure marker fails the capture with the markers' lines, whatever cabal's status was.
Otherwise cabal that didn't start fails on its own, and a status other than 0 fails the build.
A signal that ended cabal is an infrastructure error of its own, the status 5, since cabal then reported no result of the build.
`dist-infector/cache/plan.json` gives the local test suites, and each needs the one capture whose executable names the same file as its `bin-file`.
The program asks for the canonical path of each suite's `bin-file` and of each decoded capture's executable, and the decision compares those canonical paths.
Lexical normalization isn't the rule, since the real cabal starts a suite as the package's directory, `/./`, and the rest, while `bin-file` holds no `/./`.
After every capture decoded, a captured executable that doesn't start with `/` fails the campaign with the status 5.
Its line names the capture file and the executable.
The real cabal passed an absolute path in each measurement, so the campaign stops before any canonical path instead of guessing which file cabal started.
A suite's runs and the report keep the capture's spelling, so a suite gets the same first argument as under plain `cabal test`.
A plan without a local test suite fails the campaign, and so do two suites whose `bin-file` names one file, since one capture can't set up two suites.
Two captures of one file fail as duplicates, and a capture whose executable names no suite's file fails as one without a suite.
A capture that doesn't decode and one that doesn't fit the campaign's snapshot fail the campaign as well.
The request for a canonical path fails for a path that names no entry.
A `bin-file` or an executable that doesn't exist thus ends the run with that request's fixed line.

The campaign program takes its steps in a fixed order.
Help requests and the usage errors of the command line finish before the first project request.
It reads the root's regular files, its one package description, and its test suites.
`packageShape` gives the test suites and the component sources from one parse of the description.
The request for the root's regular files follows symbolic links, as cabal does when it reads a package description, and a directory never counts, not even one named `x.cabal`.
It asks once which of the component sources' candidate paths exist, decides the mutable sources, resolves each one's canonical path, and makes the session.
The root and every canonical path pass through `protocolPath`, the one place where a path from an answer turns into text.
A path with a lone surrogate fails as a path that isn't Unicode, before a path that isn't absolute.
It takes the environment's snapshot, 16 random bytes for the salt and the run id, and the path of the running executable.
An answer of another count than 16 random bytes fails the campaign with that count.
Every failure that the program can decide from these reads comes before its first write, so a run that can't start leaves the project without `dist-infector`.
It then makes the workspace's directories, lists the runs directory, and opens the journal.
It keeps the earlier runs that a record names, or every earlier run if it can't read the journal, and removes the rest.
The removal takes each named entry whatever its kind, a symbolic link without its target, and a name without an entry is no failure.
It makes the run's directory with a request that answers whether the directory is new.
A listed directory must exist, so a trace directory or the capture directory that vanished ends the run and never reads as empty.
A run directory that already exists fails the campaign, which makes everything below the run's directory new by construction.
It writes the `.gitignore` and the session file, and a failed write names the path.
It makes the capture directory just before it runs cabal once with the capture's environment.
It then reads the capture directory's entries, the markers' lines, and the build's outcome.
A marker's line comes from its bytes as UTF-8 with the replacement character for a bad byte, the first line only, and then inert text.
It reads the plan and the captures, and `decodedCaptures` decodes the captures in ascending order of their paths.
It then asks for the canonical path of each suite's `bin-file` in the plan's order and of each decoded capture's executable.
`canonicalSuiteSetups` matches those canonical paths and gives the suites' setups.
The manifest search skips symbolic links below the build root, including links on the way to an output directory.
A mutable source, a capture, or the plan that the interpreter can't read fails the campaign with its path, and a missing hash never turns into missing manifests.
A manifest that the interpreter can't read counts like one that doesn't decode, and the campaign takes either as a manifest file without a manifest.
Such a file is a hint when a mutable file lacks a current manifest.
After the runs, the program writes the report's bytes to every target, also after a write that failed, so each target that can take the report gets it.
A target that the interpreter couldn't write then ends a completed campaign with the status 5.
The failure names the first such target in the order of the command line.
A report's relative path names a file below the project root, which is the working directory.
Two targets that are one path after that join give one write, and the rule compares paths and not files, so `./a.json` and `a.json` stay two writes.
Files ending in `.infector.json` under the selected outputs are the campaign's manifest files.
A manifest is current when it decodes and its session digest, source path, and source hash fit the campaign, and the campaign ignores every other manifest.
Every mutable file needs a current manifest, and current manifests must agree on the plugin's build and, for one file, on their outcome.
Completeness applies to modules in the configured branches of components built for the test targets.

### Compiler flags as the only footprint

The only footprint in the user's build is a set of compiler flags, each passed as its own `--ghc-option=`.
One invocation builds the instrumented tree and captures the test environment.

```sh
cabal test all \
  --builddir=<build directory> \
  --ghc-option=-package-db=<plugin package db> \
  --ghc-option=-plugin-package-id=<plugin unit id> \
  --ghc-option=-fplugin=Infector.Plugin \
  --ghc-option=-fplugin-opt=Infector.Plugin:<session file> \
  --ghc-option=-fplugin-trustworthy \
  --test-wrapper=<path to infector> \
  --test-show-details=direct \
  --project-dir=.
```

The pure function `cabalTestArguments` in `Infector.Core.CabalInvocation` builds that argument vector from the build directory, the plugin's package database and unit id, the session file, the test wrapper, and the extra arguments.
Each path stays one element of the vector, because no shell reads it.
Without `-fplugin-trustworthy`, every plugin call marks the module unsafe for Safe Haskell inference.
In experiment 2, GHC inferred an instrumented module unsafe without that flag and a `Safe` importer failed, and with the flag GHC still inferred the module safe.
Command-line compiler options apply to local packages only, so dependencies from Hackage keep their store hashes and Cabal reuses their builds.
The flags belong to Cabal's reconfigure key, so their strings stay byte-identical between invocations while the mutable set and the plugin stay the same.

Experiment 3 confirmed the scope.
The plugin ran for every component of every local package, including the modules of the Custom package and the autogenerated modules of test suites, and for no store package.
The part of the plan outside the local packages stayed identical with and without the flags, and the store stayed untouched.
The `Setup` executable of the Custom package compiled without the plugin flags.
The options `-package-db=<path>` and `-plugin-package-id=<id>` each worked as one `--ghc-option=`.
Repeated `--ghc-option` values reached GHC in reverse order, which is why the plugin takes a single option.

In experiment 3, a package's own options came first on the GHC command line, then `-hide-all-packages`, then the command-line options, so `-Werror` in a package's `ghc-options` did no harm.
A `package` stanza in the user's `cabal.project` comes after the command-line options, though.
In experiment 3, `ghc-options: -fclear-plugins` in such a stanza turned the plugin off for that package without any error.
The manifest completeness check reports the resulting missing manifests as an infrastructure error whose diagnostic names a `package` stanza as the cause.

In experiment 3, coverage through `--enable-coverage` worked together with the flags.
The C compile calls of the package with C sources also received the flags and succeeded, and GHC loaded the plugin there for about 170 ms extra per C file.
Each shared-library link with the flags printed `Warning: ignoring unrecognised input '<x>.dyn_o'` for every object, and `-Werror` didn't turn that warning into an error.
The linked libraries were complete and exported the same symbols, so build-log warnings never fail a campaign.
The Custom package relinked its shared library on every `cabal test`.

### Capturing the test environment

Cabal runs each suite through the wrapper and passes it the suite executable and its arguments.
When `INFECTOR_CAPTURE_DIR` is nonempty, infector acts as the wrapper before it parses any argument, and an empty value counts as absent.
The pure function `captureDirectoryOf` decides that mode from the environment's entries.
Only the first entry of the name counts, so an empty first entry leaves the command-line tool even beside a later nonempty one.
The executable links with `-rtsopts=ignoreAll`, so GHC's runtime reads neither a `+RTS` section among the arguments nor `GHCRTS`.
Both belong to the suite, whose arguments and environment the wrapper captures.
The wrapper's environment holds the user's entire environment, secrets included, so no value of the inherited environment may reach the disk.

Before starting cabal, the parent takes one snapshot of its environment without the names that start with `INFECTOR_`, and the first entry of a repeated name counts.
The same snapshot serves the fingerprints and the later replay of each suite.
The parent starts cabal with the snapshot and three more variables.
`INFECTOR_CAPTURE_DIR` holds the capture directory, and `INFECTOR_CAPTURE_SALT` holds a fresh random salt of 16 bytes as 32 lowercase hexadecimal digits.
`INFECTOR_CAPTURE_INHERITED` holds the inherited list, which gives each variable of the snapshot as the fingerprint of its name and the fingerprints of its value's segments in order.
The list holds at least one record, since a list without records would make the wrapper write its whole environment.
The parent thus refuses to start cabal for a snapshot without variables.
A value splits at the platform's search-path separator by plain splitting, so empty segments stay and the empty value has one empty segment.
A fingerprint is a digest over the salt, its role, and its strings, and the digest reads every character, so no lone surrogate turns into another character before the hash.
The list also carries the run id of the salt and the separator.
Its rendering starts with the version 1, the run id, and the separator's code point in decimal, each followed by a semicolon.
The wrapper's observation fails when the list's run id isn't the salt's or its separator isn't the wrapper's.
Under a list of another salt every variable would look added, and at another separator a search path's whole inherited value would look set.

The wrapper compares its own environment with the inherited list and skips the names that start with `INFECTOR_`.
It writes a variable that isn't inherited with its value, and it leaves out an inherited variable whose segment fingerprints equal its record in order.
For an inherited variable with other segments, it writes the items of the new value.
The whole inherited value counts as one item at the first occurrence of the inherited sequence as one run.
Another inherited segment counts by the first index with its fingerprint, and every other segment counts as added text.
A composition is a checked type with at least one inherited item and no negative index, so neither the file nor the resolution ever holds another.
When the items hold no inherited one, the wrapper writes the whole new value instead.
The wrapper writes an inherited variable that its environment lacks as the fingerprint of its name, since it can't know the name.
The parent maps that fingerprint back to the name through its snapshot.
A `#!/bin/sh` hop in front of cabal, such as the acceptance test's cabal stand-in, strips `DYLD_LIBRARY_PATH` and `DYLD_INSERT_LIBRARIES` on macOS and adds `_`, `PWD`, and `SHLVL`, and `OLDPWD` after a `cd`.
The capture thus names no fixed list of variables, and a user who runs a suite outside cabal unsets the names that the report lists in `cabal-removed`.

Under an inherited variable's name, the capture never holds that variable's inherited value or one of its segments.
Two limits stay: a segment that cabal copied from another variable counts as added text, and so does inherited text inside a longer new segment.
The wrapper writes the run id, the executable, the arguments, the working directory, and its observation to one file in `INFECTOR_CAPTURE_DIR`, and it exits with status 0 without running the suite.
The file [`infector/fixtures/capture-files/example.json`](../infector/fixtures/capture-files/example.json) shows the format `infector-capture`.
The same executable writes the file moments before the parent reads it, so the parent reads exactly the writer's image of the file's value.
The reader decodes the file, validates it, encodes the value again, and compares the bytes, and another layout fails at the offset of its first differing byte.
A composition that the checked type refuses fails the reader with that type's defect.
A failure of the reader names its place by a path or an offset and holds no string value of the file.
A corrupted file thus never puts part of a set value into a diagnosis.
The resolution refuses a removed name that the same observation sets or composes, since no wrapper writes either.
It also refuses a set or composed name that starts with `INFECTOR_`, since the wrapper skips every such name.
The run id is a digest of the salt in a role of its own, so the parent refuses a capture of another campaign as stale.

The wrapper's decision is a pure function of the separator, its environment, its arguments, and its working directory.
The first argument is the suite executable, and the rest are the suite's arguments.
The salt comes from `INFECTOR_CAPTURE_SALT` and the inherited list from `INFECTOR_CAPTURE_INHERITED`.
For each of the two, the first entry of a repeated name counts, and an empty value counts as absent.
On success, the wrapper writes the capture to `<digits>.json` in the capture directory, leaves no other file there, writes nothing to its output streams, and exits with status 0.
The 16 hexadecimal digits render the protocol's digest of the executable argument's code points in UTF-8, so each suite executable gets a file of its own.

The protocol fails closed.
A failure writes no capture file and exits with status 5.
It writes the marker `<digits>.failure`, which holds the failure's line and a line feed, and standard error holds `infector: capture failed: ` followed by that line.
Without any argument, the marker takes the fixed name `missing-suite-executable.failure`.
The line is a kebab-case code and at most a variable's name, and it never holds a value, an argument, or a path.
The line holds the name only when no character of the name is in Unicode's general categories Cc, Cf, Zl, Zp, Cs, Co, or Cn.
Otherwise the line is the code alone, so a control character, a line or paragraph separator, or a bidirectional control never breaks or reorders it.
The decision's codes are `missing-salt`, `malformed-salt`, `missing-inherited-list`, `malformed-inherited-list`, `missing-suite-executable`, `argument-not-unicode`, and `working-directory-not-unicode`.
The observation adds `name-not-unicode`, `value-not-unicode` with the variable's name, `inherited-list-of-another-run`, and `inherited-list-of-another-separator`.
A capture directory that refuses the file gives `unwritable-capture-directory` on standard error, and no file appears.
Any other synchronous failure in wrapper mode, such as a working directory that the operating system can't give, ends with status 5.
Standard error then holds `unexpected-failure` after the prefix, as long as it accepts the line.
The wrapper then writes nothing else, so no message of GHC's with a path escapes.
Three known cases end with another status: a broken standard error, an asynchronous exception, and a runtime that stops the process itself.
When more than one failure applies, which one the wrapper names stays unspecified.
Text that goes to the disk must be valid Unicode.
infector decodes its environment, its arguments, and its paths as UTF-8 whatever the locale, and it writes UTF-8.
A byte that isn't UTF-8 decodes as a lone surrogate, so a changed value or an argument with such a byte fails.
The inherited list is one environment string, so the operating system's limit for one string bounds its length, and a failure to start cabal is an infrastructure error.
The pure half of the protocol lives with its tests in `Infector.Core.CaptureProtocol`, `Infector.Core.EnvironmentChange`, `Infector.Core.CaptureFile`, and `Infector.Core.CaptureWrapper`.

The campaign key covers only the captured changes.
Each suite invocation receives a private `HPCTIXFILE` so that GHC can record its coverage independently.

Experiment 4 confirmed the capture.
One `cabal test` invocation configured and built everything and called the wrapper once per suite, also for the Custom package.
With wrapper exit status 0, cabal printed `Test suite <name>: PASS` and exited with status 0.
With a nonzero wrapper status, cabal reported the suite as failed and exited with status 1.
The wrapper ran in the package directory with its physical spelling.
Its arguments were the absolute path of the suite executable, equal to `bin-file`, followed by the `--test-option` values in order.
In the verifier's gate with cabal 3.16, that path was the package's directory, `/./`, and the rest, while `bin-file` named the same file without `/./`.

In experiment 4, cabal set `<pkg>_datadir` to `<package directory>/.` for every local package of the project, not only the suite's own, and `HASKELL_DIST_DIR` to the unit's `dist-dir`.
It set `HPCTIXFILE` to `<dist-dir>/hpc/vanilla/tix/<suite>.tix` only under coverage, and it put the `bin` directories of `build-tool-depends` executables in front of `PATH`.
It set no library path variable, because the suites linked Haskell libraries statically.
In the verifier's gate, cabal set `HASKELL_DIST_DIR` to a relative path and `<pkg>_datadir` to `<package directory>/.`, changed no search path, and removed no variable.
A variable set for the cabal process, such as `INFECTOR_CAPTURE_DIR`, reached the wrapper unchanged.
The captured executable, run with the captured directory and environment, passed a test that reads data files, and without `<pkg>_datadir` that test failed.
Under `--enable-coverage`, a wrapper that didn't run the suite still made cabal report a pass without a coverage error.

Experiment 4 showed that the wrapper flag belongs to the reconfigure key.
Adding `--test-wrapper` after a `cabal build` with the same plugin flags reconfigured every local unit, libraries included, while `--test-show-details` didn't count.
With a plugin that returned a fingerprint, no module recompiled during that reconfigure.
A `cabal build` with the identical wrapper flag avoided that reconfigure and didn't run the wrapper, and repeating the same `cabal test` rebuilt nothing.
When the campaign needs a separate `cabal build`, it passes the same `--test-wrapper` to the build and to the `cabal test` that captures the suites.
The earlier `cabal test all:tests --dry-run` can list configuration changes without applying them.
On containers at `953428ad`, a second campaign kept the 18 local `setup-config` files and all 15 suite executables unchanged.

When no capture appears, the CLI derives the environment from `plan.json` and the `.cabal` files, and the report states that it did so.
The derivation reproduces the variables that experiment 4 observed, `<pkg>_datadir` for every local package, `HASKELL_DIST_DIR`, `HPCTIXFILE` under coverage, and the additions to `PATH`.
The source shows that a `Setup` script that uses a Cabal library older than 3.0 drops the wrapper flag, which is one known cause.

### Reading the build plan

The build plan lives at `<builddir>/cache/plan.json`.
For each unit, the CLI reads `id`, `pkg-name`, `type`, `style`, `pkg-src.path`, `dist-dir`, `component-name`, `bin-file`, `depends`, and `exe-depends`.
Experiment 3 found that not every unit carries every field, so the decoder accepts missing fields.
In that experiment, a store unit had the `style` value `global` and no `dist-dir`, and a unit from the global package database had the `type` value `pre-existing` and no `style`.
Such a pre-existing unit also carries neither `component-name` nor `components`, and four of the six units in the plan of the plain end-to-end fixture are of that type.

The reader `decodeBuildPlan` in `Infector.Core.BuildPlan` reads the plan leniently and ignores every member that it doesn't use.
It shares its readers of JSON members with the manifest reader through the module `Infector.Core.JsonMembers`, and each reader keeps its own failure type.
It needs `compiler-id` and `install-plan`, and each unit's `id` and `pkg-name`.
It reads a unit of either shape as a list of components, and a pre-existing unit without either shape as a unit without components.
A unit of another type with both shapes or with neither fails, and so do an unknown component name and a member of the wrong type.
Each failure names the path of the member at fault.
Three pure queries answer what the CLI asks of a plan.
They give the test suites of local units with their suite ids `<pkg-name>:test:<name>`, executables, and `dist-dir`s, and the local units with their source paths.
They also give the local unit that owns a file, whose `dist-dir` is the longest prefix of the file's path at a directory boundary.
A library's `dist-dir` is a prefix of its suite's `dist-dir`, so the longest prefix decides between them.
The search for the owning unit keeps absolute and relative paths apart, and a path is absolute exactly when it starts with `/`.
A relative path is never below an absolute `dist-dir`, and an absolute path is never below a relative one, even when their components agree.
A final or a doubled `/` doesn't matter, and of two `dist-dir`s with the same components, the unit that comes first in the plan wins.

Whole-package units from Custom or Hooks builds carry a `components` object instead of a `component-name`.
The decoder accepts both shapes, including a `setup` entry in that object and a `bin-file` inside a suite's entry, and it normalizes `pkg-src.path`.

In experiment 3, a local unit of one component carried a `component-name` such as `lib` or `test:<suite>`, and an executable or a suite also carried `bin-file`.
The `components` object of the Custom package had the keys `lib`, `test:<suite>`, and `setup`, each with its own `depends` and `exe-depends`, and `bin-file` sat inside the suite's entry.
Its dependency lists omitted dependencies inside the package.
The value of `pkg-src.path` ended in `/.` where the project said `packages: .`.
Local unit ids looked like `alpha-0.1.0.0-inplace` and `alpha-0.1.0.0-inplace-alpha-test`.
A `dist-dir` had the form `<builddir>/build/<arch>-<os>/ghc-<version>/<package>-<version>`, with `/t/<suite>` appended for a suite.

### Mutable source files

Mutable files are the `.hs` and `.lhs` modules of library, sub-library, foreign-library, and executable components of local packages.
The CLI reads each `.cabal` file with `Cabal-syntax` and uses the flags, target platform, and compiler in Cabal's plan to select the active branches.
Test-suite and benchmark sources never mutate.
Preprocessed sources, generated modules, and signatures stay out of the set, each with a recorded reason.
Boot files are never candidates, so they carry no reason.
Two pure steps in `Infector.Core.MutableSources` find the mutable files of a package.
`configuredSources` resolves the package description with Cabal's `finalizePD` before collecting its source directories, main files, and modules.
An implicit project with a single unconditional library and an unconditional dependency from a test suite can use the declared sources directly.
The build plan supplies the configuration for other projects.
`mutableSources` then decides with a predicate over existing paths, so it reads no file itself.
For each module, the first existing candidate in the order of the source directories is mutable, and within one directory the suffix `.hs` comes before `.lhs`.
It leaves a module out as `autogenerated`, `signature`, `preprocessed` when only a file with a preprocessor's suffix exists, or `not found`.
A main file has one candidate in each source directory, and the decision takes each main file on its own.
A main file without an existing candidate stays out as `not found`, whatever its suffix.
Otherwise the suffix of its `main-is` decides, compared case-sensitively.
With `.hs` or `.lhs`, the first existing candidate is mutable, and with the suffix of a preprocessor, the main file stays out as `preprocessed`.
With any other suffix or none, as for `main.c` or `Main`, it stays out as `not haskell`, because it isn't a Haskell source file.
The decision never normalizes a directory's spelling beyond the empty prefix of `.`, so `./src` gives `./src/A.hs`, and two spellings of one directory give two paths for one file.
Both the CLI and the plugin identify a file by its canonical absolute path, its real path.
Experiment 3 showed that cabal and GHC see the physical directory, such as `/private/tmp` for `/tmp` on macOS, so the CLI resolves its own paths the same way.

A mutable file of a built component without a manifest is an infrastructure error and never means zero mutants.
When two components compile the same file, the CLI [measures edits shared by both Cabal units](adr/measure-edits-shared-by-cabal-units.md).
A switch missing in another unit receives `partial-occurrence` with the names of units that omitted it.
The baseline accepts trace markers from every installed switch.
Conflicting manifests within a unit and conflicting records for one mutant ID still fail the campaign.
A manifest whose source hash differs from the current file is stale.

### Plugin provisioning

The CLI embeds the plugin sources and builds them with the user's GHC.
It keeps one immutable cache entry per combination of infector version, a digest that the CLI computes over the embedded plugin sources, and compiler binary interface tag.
The entries live under the user cache directory, `$XDG_CACHE_HOME/infector`, which defaults to `~/.cache/infector`.
An advisory lock from the operating system serializes the construction of an entry.
The plugin depends only on GHC boot packages, so the build needs no store entry and no package index.

Before it builds the bundled plugin, the CLI reads the compiler's path and id, its binary interface tag, and the version of cabal-install from `cabal path`.
The bundled plugin serves any release of GHC 9.10, 9.12, or 9.14.
It needs cabal-install 3.16.1.0 or any later release of 3.16 or 3.18.
The record [serve every patch release of a verified series](adr/serve-every-patch-release-of-a-verified-series.md) gives the reasons.
`Infector.Core.Toolchain` reads a GHC release from a compiler id of `ghc-` and three numeric components, the last at least 1.
It reads a cabal-install release from a version of four numeric components.
It refuses any other text as it refuses an unserved release, so a prerelease id such as `ghc-9.14.0.20250819` gets no campaign.
One definition, `servedToolchains` of `Infector.Core.Toolchain`, lists the earliest served release of each served series for the check and for its failure.
The earliest served release of cabal-install 3.16 is 3.16.1.0, because `cabal path` of 3.16.0.0 reports no binary interface tag.
Under any other toolchain, the campaign stops with status 4 before cabal builds anything.
Its line names each served series, the earliest served release where the series' first release isn't served, and the compiler id and cabal-install version that cabal reported.

```text
infector: can't load the compiler plugin: the bundled plugin requires GHC 9.10, 9.12, or 9.14 with cabal-install 3.16 (3.16.1.0 or later) or 3.18, but the campaign found ghc-9.8.4 with cabal-install 3.18.2.0
```

Both reported values go through `inertText`, as other text from outside infector does.
The check comes before the tag, so a cabal-install that reports no tag, such as 3.14, gets the same line.
A served toolchain without a tag also stops with status 4, since the tag keys the cache entry.
With `--plugin-package-db` and `--plugin-unit-id`, the campaign skips the check.
The bounds of both packages admit the boot packages of GHC 9.10.1, the first release of the oldest served series.

Experiment 3 showed that those dependencies alone don't keep cabal off the network.
With the normal cabal directory, `--active-repositories=:none` and `--offline` built the plugin with the network blocked.
With an empty `CABAL_DIR`, the build failed, because cabal first tried to download the root metadata of every configured secure repository.
A configuration file without any `repository` stanza avoided that bootstrap, and the build then needed only GHC's global package database.
Provisioning passes such a configuration file and an explicit build directory inside the cache entry.

```sh
cabal --config-file=<configuration without repositories> \
  --active-repositories=:none build --offline \
  --with-compiler=<path to ghc> --builddir=<cache entry>/dist
```

In experiment 3, the in-place package database was `<builddir>/packagedb/ghc-<version>`, and the build produced both a shared and a static library by default.
The CLI reads the plugin's unit id from the same build's `plan.json`, in the `install-plan` element whose `pkg-name` names the plugin, whose `style` is `local`, and whose `component-name` is `lib`.

Experiment 3 also showed that every build of a plugin has the same unit id, `<name>-<version>-inplace`, whatever its flags or sources, so the unit id identifies nothing.
Cabal didn't notice a plugin rebuilt in place and stayed at `Up to date`.
GHC records the plugin's shared library as a file usage, yet only components that cabal rebuilt for other reasons picked up the new plugin.
One build then mixes two instrumentations.
For that reason the plugin's identity includes its build fingerprint, which every manifest carries and the campaign key takes from the manifests.
The plugin computes that fingerprint itself while it compiles, and the CLI names a cache entry by a digest of its own.
The CLI never recomputes the plugin's build fingerprint and never requires the two digests to be equal.
It compares the build fingerprints of a campaign's manifests with each other and puts their common value into the campaign key.
The path of a cache entry carries the CLI's digest, which still changes with the embedded sources.
As a result, a changed plugin changes the entry and the `-package-db` path, the compiler flags change, and cabal rebuilds.
infector never rebuilds an entry in place.

## Execution engine

The engine follows a functional core behind ports.
Pure functions under `Infector.Core` make every decision: what to run, deadlines, classification, and state transitions.
Thin adapters under `Infector.Adapter` perform the effects on files, the clock, the environment, and processes.
The ports cover the build, the project, manifests, traces, processes, timers, the journal, version control, sources, and the report sink.

Each suite runs twice with `INFECTOR_TRACE` set to a fresh directory.
A suite reaches a mutant if either successful baseline records the mutant ID.
A baseline that doesn't exit with status 0 fails the campaign, and the failure names its output files.
A traced name that isn't the id of a mutant of the campaign fails the campaign too.
Every suite's ending counts before any traced name, so a failed baseline wins over an unknown name in another suite.
Each mutant then runs in its reaching suites one at a time until `classifyMutant` decides.
A run gets the suite's resolved environment without any name that starts with `INFECTOR_`, plus `INFECTOR_TRACE` and, for a mutant, `INFECTOR_ACTIVE`.
It passes with status 0 and fails with any other status or a signal, and it has a witness exactly when its trace directory holds the mutant's id.
Only the active mutant's guard writes during a mutant's run, so its trace directory holds nothing or exactly that id.
Any other name there fails the campaign as an infrastructure error, since the run then didn't run the campaign's build.

The serial mutant phase is a pure state machine in `Infector.Core.MutantPhase`.
`startMutantPhase` takes a map from each mutant id to its reaching suites, each suite with a value of the caller's, and gives a `MutantPhase`.
A step is `RunNext`, `MutantDecided`, or `PhaseComplete`.
`RunNext` holds the mutant, the suite, the input's value for that pair, and a continuation that takes that run's observation and gives the next step.
`MutantDecided` holds a mutant, its status, which the end holds too, and the next step.
Each mutant leaves the phase through one such step, after its last run and before the next mutant's first run.
The program gives each suite its setup and its number, which `numberedSuites` counts from 1 in ascending order of the ids, so a run needs no lookup that could miss.
`baselineReach` likewise gives each mutant its reaching suites with the values that the caller gave beside their baselines.
`PhaseComplete` holds every mutant's status.
The mutants follow the ascending order of their ids, and each mutant's suites follow the ascending order of their ids.
A mutant leaves the phase once `classifyMutant` decides it, so a `killed` verdict in its first suite ends its runs.
A mutant without a reaching suite ends `not reached` without a run.
The phase never asks for a run outside the reach or for one pair of a mutant and a suite twice.
The adapter only starts the run that a step names and feeds the observation to the continuation.
At each decision of a measured mutant, the program writes that mutant's line before it takes the next step.

The campaign program runs each suite's baseline in ascending order of the suites' ids, each in a trace directory that it makes just before the run.
A baseline's output goes to the files beside that directory, and the program then reads the directory's entries.
Each run that the mutant phase asks for gets a trace directory that the program makes just before it.
The run's observation comes from its ending and that directory's entries.
A suite that doesn't start fails the campaign with the suite's id and its executable, for a baseline and for a mutant's run alike.
The requests that start cabal or a suite answer nothing for a process that didn't start, so no ending can stand for it.
A failed baseline or a failed run thus never covers such a process.
`endingOfCode` turns the exit code that the process library reports into an ending.
The code 0 and a positive code are the status, and a negative code is the signal of its absolute value.

The pipeline's other decisions sit around that phase.
`currentHashes` keys each mutable file's digest by its source path for `campaignMutants`, and a file without a digest has no entry.
`reportedFiles` joins the campaign's mutants with the phase's statuses for the report, and a mutant without a status fails the campaign.
`outcomeExit` produces the output lines and exit status for the command.
Completed campaigns print locations, source changes, reaching suites, and replay commands for undetected or inconclusive mutants.
The summary counts every status that occurred.
A replay also prints the verdict for the requested mutant.
The [scheduler](#scheduler) confirms a concurrent timeout in isolation when the mutant still needs a verdict.
Each invocation receives a fresh temporary directory and a separate coverage file beside its trace directory.
`Infector.Core.SuiteRun` holds a run as a value.

### Baseline

When the plan includes a mutant to measure, the baseline runs each suite twice, alone, on the instrumented binary with tracing on and no active mutant.
Any failure, or a mix of a pass and a failure, aborts the campaign with exit status 3.
A suite's reached set is the union over both runs, and its baseline duration is the longer run.
If at least two mutants can run together under `--jobs`, the campaign checks for interference by running suites concurrently without an active mutant.
The concurrent check can include more than one instance of a suite.
The campaign excludes runs that the journal can supply and duplicates whose representatives already have conclusive records.
Each mutant waits for at most one earlier representative, so a chain of dependencies can occupy only one slot at a time.
The number of remaining mutants without dependents bounds the possible overlap.
The campaign applies the bound to each suite and to the selection as a whole.
The check changes neither the reach nor the deadlines.
A suite that fails the check runs alone for the rest of the campaign.

### Deadlines

A deadline counts microseconds, and the monotonic clock counts nanoseconds.
`Infector.Core.Duration` defines `Microseconds` and `Nanoseconds` and holds every conversion between the two types.
A run's deadline is the larger of a floor and a factor times that suite's baseline duration, measured on a monotonic clock.
The factor defaults to 3 and the floor to 5 seconds, and `--timeout-factor X` and `--timeout-floor SECONDS` replace them for one campaign.
The CLI rounds the product up to a whole microsecond, and the largest `Int` of microseconds caps the deadline.
The run expires once the [supervisor's clock](#interruption) reaches the deadline, counted from the start of the wait.
The native report counts a mutant under `timeout` if a run expired in isolation and no suite killed the mutant.

### Output cap

The poll that checks a run's deadline also reads the sizes of the run's two output files.
When both files together exceed 67,108,864 bytes, which is 64 mebibytes, the CLI ends the run's process group with `SIGKILL` and records `output limit`.
A run at or past its deadline at the same poll counts as `timeout`, and a run that ended before the poll keeps its own ending.
The cap bounds every run with a deadline, including the concurrent baselines of the interference check, and the two isolated baselines run without it.
A run can pass the cap by what it writes between two polls, which come up to ten milliseconds apart.
After each isolated baseline, the request `CapturedBytes` adds the sizes of the files at its two output paths, and a file that the suite removed counts none.
The campaign takes the larger of a suite's two baselines and compares it with the cap by the rule of the poll.
The poll takes the sizes from the files that it opened for the run.
A suite that truncates, replaces, or removes its output gets no line, and its later runs can still end at the cap.
A suite beyond the cap gets a progress line before the first mutant runs, and its reach and its deadline stay the same.
The record [cap the captured output of a run at 64 mebibytes](adr/cap-the-captured-output-of-a-run-at-64-mebibytes.md) explains the value.

### Process supervision

Each run starts a fresh process with `close_fds = True`.
Every run, like every other child, leads a process group of its own, which the adapter ends with `SIGKILL` on timeout before it reaps the leader.
Standard input comes from `/dev/null`, and standard output and standard error go to separate files, so no pipe can apply back-pressure.
Each run gets its own `TMPDIR` and `HPCTIXFILE`.
The run-specific paths override the values inherited from Cabal.
The adapter removes every inherited variable whose name starts with `INFECTOR_` and then sets the run's own values.
Each reusable measurement reaches the journal and `fsync` returns before another run takes the free slot.
A `SIGKILL` can lose work that hasn't reached the journal, including every run in flight.
After a power loss the newest records can be missing.
The run's directory stays until a later campaign removes it.

The CLI starts [a guard for each command](adr/stop-command-groups-when-the-campaign-dies.md), including the compiler and package queries, Git, Cabal, and every suite.
The guard runs from the same executable and starts the command in its own process group.
Only the campaign and the guard hold the two ends of a private socket.
If `SIGKILL` ends the campaign, the guard detects the closed socket and sends `SIGKILL` to the command's group.
The campaign writes no report for that signal.
The project lock closes on exec, so a restart can take the lock while the guard finishes cleanup.
If the guard itself also dies or a process leaves the group, cleanup can't reach every process.

The guard checks the leader's exit with `waitid` and the flags `WEXITED`, `WNOHANG`, and `WNOWAIT`.
Even on a normal exit, the guard ends any remaining members of the group before it reaps the leader.
The group ID stays reserved until the guard sends its last signal.
The guard distinguishes a failure to start from the command's exit status or signal.
The executable passes `newGuardedSupervisor` an action that returns its own absolute path.
`interpretProject`, the interpreter that the public library exports, uses `newSupervisor`, which starts commands directly and leaves no guard to act after the caller dies.
The executable links with `-threaded`.
The record [run test suites as opaque processes](adr/run-test-suites-as-opaque-processes.md) explains why the engine treats each suite as an opaque process.

### Interruption

The record [report an interrupted campaign and end by its signal](adr/report-an-interrupted-campaign-and-end-by-its-signal.md) explains this design.
`main` first gives `SIGCHLD` its default action.
On Linux an ignored `SIGCHLD` survives the exec, and the kernel then reaps every child at once, so no wait could learn how a child ended.
`main` then installs a handler for `SIGINT`, `SIGQUIT`, `SIGTERM`, and `SIGHUP`.
The first of them only sets the record of the supervisor in `Infector.Adapter.Supervisor` with the reading of the supervisor's monotonic clock.
A signal less than a second after the first is the same interruption and changes nothing, as `recordDelivery` of `Infector.Core.Interruption` decides.
That covers a signal that reaches infector twice, such as a terminal's `SIGINT` that a wrapper forwards as well.
A test sets the clock for that second, for cabal's grace, and for a run's deadline, since the supervisor reads it through a capability of its own.
The supervisor is an explicit capability of `interpretProjectWithin` and `performWithin`, and no exception reaches the pure program.
The project's lock waits, and so do eleven requests.
They include Cabal, a suite's run with or without a deadline, `AwaitRun` for concurrent runs, the two reads of an interface, and the plugin's provision and registration.
`ReadProjectCompiler`, which asks `cabal path` for the project's compiler, and the two reads of Git wait as well.
Each notices the record before it starts and at every poll of its wait.
A wait covers the child's end and, for a request that reads the child's output, the end of that output.
The polls start a tenth of a millisecond apart and back off to ten milliseconds.
When a signal interrupts a wait, the interpreter ends the child's group, reaps the child, and answers `InterruptedBy` with the signal.
An `AwaitRun` request can still deliver results that workers finished before the signal.
The program collects the outstanding answers and saves completed runs before writing the partial reports.
A request that reads the child's output also stops its reading thread and closes infector's end of the output.
A process outside the child's group that still holds the output, such as a daemon that Git started, thus can't hold the interruption, and its next write fails.
A suite's group gets `SIGKILL` at once, as at its deadline, and so does the group of each helper that writes nothing into a build directory.
Those helpers are Git, the compiler's `--info`, the package tool, and the two reads of an interface.
Cabal's group, for the build, the plugin's provision, and `ReadProjectCompiler`, gets `SIGTERM` first, so cabal and GHC can remove the files that they wrote half.
Cabal has two seconds to exit.
The guard sends the group `SIGKILL` when Cabal exits or the grace period ends, whichever comes first.
In six interruptions of parsec's cold build, infector ended within a tenth of a second of the signal and left no process of cabal's group behind.
The grace thus leaves room for a loaded machine and still bounds the delay of an interruption.
A child that ended while the record held a signal counts as interrupted too, since the signal may have reached it as well.
A signal to a whole process group or session reaches the child and infector at once, and the child can end before infector's handler records the signal.
A child that an interrupting signal ended thus gets a twentieth of a second on the supervisor's clock for the record.
A record in that time interrupts its wait as well.
A suite's run that such a signal ended without a record counts as a failed run in the campaign's report but gets no record in the journal.
That's the case of a suite that alone got `SIGTERM`, for example.
The core decides that from the signal that the interpreter's `DeadlineRunEnding` names, so the next campaign runs that mutant's suite again.
A request that doesn't wait never looks at the record, so it completes, and the next request that waits answers at once.
A failed cleanup of the plugin's unfinished provision never replaces the interruption that ended it.
A plugin library whose path holds a semicolon gets a link in a temporary directory, and the rest of the program runs below that link.
A failed removal of that directory ends the program with the request's line, but not once the record holds a signal.
The guard sends the group's last signal before it reaps the leader.
Every child leads a group of its own, so a signal to infector's group reaches infector alone.
Cabal leads a session of its own, so it has no controlling terminal, and a terminal's signals and job control never reach it or its compilers.
Its writes to the terminal thus never stop under `stty tostop`.
The cost is that no program under cabal can open `/dev/tty`.
Git and SSH ask there for a credential when cabal fetches a `source-repository-package` over HTTPS or SSH, so such a fetch fails instead of asking.
A credential helper or an SSH agent has to supply the credential.
Cabal and GHC write the same bytes to the terminal as before.
Two campaigns on parsec under a pseudo-terminal of 120 columns compared them.
One ran cabal in infector's own group and session, and the other in a session of its own.
Their output before infector's first line was identical byte for byte, apart from the clone's directory and the process ids in GHC's temporary paths.
That output held GHC's coloured warnings with their links, 84 lines with escape sequences, and 42 lines of `[n of m] Compiling` and `Linking`.
Both signals reach GHC and the linker in cabal's group together with cabal, and the next campaign builds again from what cabal left.
The final group signal reaches even a process that ignored `SIGTERM` and outlived Cabal.

The core decides the rest.
An interruption before the first mutant's run gives one line, such as `infector: interrupted by SIGTERM before the first mutant ran`, and writes no report.
Among the mutants' runs, no interrupted run gets a record.
The program takes the remaining answers from the active workers before marking every undecided mutant as `pending`.
A mutant whose line the campaign wrote, a duplicate included, keeps that line's status in the reports.
The campaign then writes each requested report and the two lines below, and it neither compacts the journal nor removes a run's directory.

```text
infector: 20 killed, 1 survived, 44 not-reached, 24 pending
infector: interrupted by SIGINT with 24 of the 45 mutants to measure left, and the same command continues from the journal
```

With `--fresh`, the second line ends with `and the same command without --fresh continues from the journal`, since `--fresh` would start another journal.

The status `Interrupted` of `Infector.Core.ExitStatus` names the signal.
`endWith` ends the process by the signal's default action, so a shell reports 130, 131, 143, or 129.
GHC's [`shutdownHaskellAndSignal`](https://github.com/ghc/ghc/blob/ghc-9.14.2-release/rts/RtsStartup.c#L692-L741) signals the whole process and then exits with 255 if control returns.
On macOS another thread can receive that signal too late.
In infector the calling thread restores the default action, unblocks the signal, and sends it to itself with [`raise`](https://pubs.opengroup.org/onlinepubs/9799919799/functions/raise.html).
One C call keeps all three operations on the same thread.
As process 1, infector exits with 128 plus the signal's number because the signal's default action can't end that process.
A signal after the last request that waits lets the campaign complete its lines and reports, and `endWith` then ends the process by that signal as well.
A report that an interrupted campaign can't write gets its line, and the process still ends by the signal.
GHC's runtime runs each Haskell handler in a thread of its own once a capability is free, so a busy campaign can reach `endWith` before the handler ran.
A C handler in `infector/cbits/signal_arrival.c` thus notes the first interrupting signal in front of the runtime's handler, and `endWith` takes that note when the record is empty.
A second signal comes a second or more after the first.
It sends `SIGKILL` to the group of every running child, cabal's in its grace included, and then ends the process by that signal at once.
A `SIGHUP` or `SIGTERM` that infector started with ignored stays ignored, and the check of that disposition loses a signal that arrives in its instant.
GHC's runtime already replaced the dispositions of `SIGINT` and `SIGQUIT` that infector started with, so both always reach the handler.
`SIGTSTP` stops infector alone, since every child leads a group of its own, so the running suite or cabal goes on until infector continues.
While another campaign holds the project's lock, the interpreter writes `infector: waiting for another campaign in this project to end` once and polls the lock.
The CLI handles a forced stop through [process supervision](#process-supervision).
Suites get no grace period.

### Scheduler

`infector run` runs one suite at a time by default and with `--jobs 1`.
With a higher limit the [scheduler](adr/run-independent-mutants-in-parallel.md) fills free slots from independent mutants in ascending ID order.
The pure state machine in `Infector.Core.ParallelPhase` tracks ready mutants, running mutants, and mutants waiting for a representative.
It waits for eligible representatives before deciding whether to skip a duplicate.
Each mutant has at most one run in flight.
Its chain follows suite IDs in the same order as a serial run.
Ordering by baseline duration could change which suite detects a mutant first between campaigns.
The first failing suite with an activation witness decides `killed` and stops the chain.
Reused records feed their observations to the same decision without starting a process.

The core supplies all outstanding runs to `AwaitRun` and takes one completion at a time.
Each run has a unique trace directory, a deadline, output paths, and a continuation.
The interpreter starts only the new runs and returns a completion through the corresponding continuation with the start and end readings of the monotonic clock.
The core checks the trace and appends each eligible record before scheduling a replacement.
Only the interpreter performs I/O.
The adapter [waits for workers](https://hackage-content.haskell.org/package/base-4.22.0.0/docs/Control-Concurrent.html) even when an exception ends the program.

A timeout under load stays provisional until the suite runs alone.
The scheduler confirms it before advancing to another suite for the same mutant.
A later detection can then stop the chain without leaving a gap in the journal.
The confirmation uses the suite's number plus the number of suites for its trace and output paths.
The journal never records a provisional timeout.
An interruption stops further starts and ends every active group.
Final verdicts for the same observations are independent of the order of completion.

### Journal and resumption

The journal `dist-infector/infector/journal.jsonl` sits beside the runs directory, and no campaign removes it.
Each reusable run of a mutant appends one record, one line of JSON, through the request `AppendDurably`.
The interpreter opens the file for appending without following a symbolic link, writes the line, calls `fsync`, and answers only then.
An append that creates the file calls `fsync` on the directory as well.
A record survives the death of infector after the append returns.
A short write or a full disk can leave part of a line at the journal's end, which the next campaign cuts off.
Every other write of the journal goes through `WriteFileDurably`.
That request writes `.journal.jsonl.tmp` beside the journal, calls `fsync` on it, renames it over the journal, and calls `fsync` on the directory.
A record holds `format`, `mutant`, `suite`, `executable`, `inputs`, `run`, `number`, `ending`, `witness`, and one time, in that order.
The time of a run that timed out is `deadline-microseconds`, the deadline that the run reached.
The time of any other run is `elapsed-microseconds`, from clock readings just before and after the run, rounded up to whole microseconds.
The format number is 1, and `journalFormat` of `Infector.Core.Workspace` keeps it beside the code that reads it.
The member `executable` is the digest of the suite's executable, and `inputs` holds the digest of each input that the campaigns share.
The members `run` and `number` name the run's directory and the suite's number in it, which locate the run's output files.
A record depends on no other record, so the order of the runs never changes what a record says.

The shared inputs follow the campaign key, each as a digest.
The input `tool` covers the bytes of the running `infector` executable, and `plugin` the plugin identities of the current manifests.
The input `compiler` covers the plan's compiler and platform and the optional `abi-tag` that `cabal path` reports for the project compiler.
The tag enters the digest even when the caller supplies a plugin registration.
The input `units` covers the unit ids of the build for the tests.
The input `manifests` covers the bytes of each current manifest, and `sources` the session and the hashes of the mutable files.
The input `environment` covers each suite's arguments, its working directory, and the changes of its environment that the capture kept.
The tool's own code fixes the output cap and the count of baselines, so `tool` covers them.
No input covers `--timeout-factor` and `--timeout-floor`, since a record holds its run's time and each campaign compares that time with its own deadline.
A deadline also follows from the baselines' times, which differ between campaigns, so a record holds its run's time instead.
A record of a run that ended holds while its time is within the suite's deadline.
A record of a run that timed out holds while its deadline is at least the suite's.
A suite's executable is an input of its records alone, so a change of one suite keeps the records of the others.
The selection is no input, since `--suite`, `--mutant`, `--since`, and `--mutate-package` change which mutants a campaign measures in which suites and never what a run gives.
The inputs and the executables cover every suite under `--suite` too, so campaigns with different suites share their records.
`--mutate-package` also decides the session, though, and a session without another package's sources builds other executables and manifests.
In a project of more than one package, a campaign with another package selection thus takes no record, and its compaction drops the records of the other selection.
Reuse trusts that a run's outcome follows from these inputs.
No input covers a file that a suite reads at run time, such as test data, and the capture keeps no inherited value, such as a test seed.
A suite whose outcome depends on such a file or such a variable needs `--fresh` after it changes.

A campaign removes the journal's temporary file and reads the journal after it lists the runs directory.
`decodeJournal` counts the bytes after the last line feed as absent, and a line that doesn't decode or holds another format gives no record and no failure.
When the journal ends in such an incomplete line, the campaign writes the journal again with every byte before that line.
Its first append thus starts a line of its own.
The campaign then removes the earlier runs that no record names, and it drops no record until its measurement completes.
After both baseline passes, it digests the inputs and each suite's executable, each before the next read, so it holds the bytes of one executable at a time.
An `infector` executable that it can't read ends the campaign with the status 5.
A suite's executable that it can't read gets no digest, so that suite's runs get no record.
`keptRecords` of `Infector.Core.Workspace` keeps the newest record of each pair of a mutant and a suite whose inputs equal the campaign's.
The suite's executable must equal the recorded one or be one that the campaign can't read.
The run's entry must itself be a directory, which its own status shows without following a link.
`journalReuse` takes each kept record whose suite's executable the campaign read and whose time the suite's deadline holds.
A reused record's output files thus stay where the report names them.
`decidedFrom` of `Infector.Core.MutantPhase` gives the measured mutants that the reused records decide, without a mutant that `--group-duplicates` may skip as a duplicate.
`--mutant ID` takes no record of its mutant.
If the mutant needs measurement, the campaign journals the runs and a later campaign takes the newer records.
Once the mutant phase completes, the campaign writes the journal with exactly the kept records of the journal and of its own appends, when the bytes differ.
Only then does it remove the earlier runs that no kept record names.
No stop thus leaves a record that names a removed run, and a campaign stopped before its measurement completes leaves every earlier record in place.
A kept run keeps its whole directory, with its baselines and the directory of a run that ended without a record.
`--fresh` writes an empty journal before the earlier runs go, so the campaign reuses nothing.

When the campaign can't read a journal that exists, it writes the line `infector: can't read the journal PATH, so this campaign takes none of its records`.
It leaves that journal and every earlier run in place and appends its records to the journal.
When those appends work, as for a file without read permission but with write permission, the campaign replaces the journal with its own records once its measurement completes.
When they don't, as for a file without any permission, the campaign ends at its first record, and `--fresh` replaces the journal.
When the campaign can't write the journal, it ends with the status 5 and the line `infector: can't write PATH`, as for every other file that it can't write.
With `--fresh`, that happens before cabal builds anything, though after cabal's dry run when the campaign makes one.
Otherwise, it happens at the cut of an incomplete line or at the first record.

The model world stands in for `SIGKILL` with `interruptAfter`, which stops the program after any number of requests.
A property gives the world a journal of an earlier campaign with the same inputs or with others.
It stops a campaign and then another after any number of requests each.
At each stop, every record names a run whose entry is a directory, and the first stopped campaign drops an earlier record only after its last run.
A third campaign ends with the lines, the status, the reports, and the records of a campaign that nothing stopped, and it runs exactly the runs that the journal lacks.
A test sends `SIGKILL` to infector alone during the second mutant's run.
The suite's group ends on its own, the next campaign measures only the second mutant, and a third measures neither.

## Result model

`equivalent` means that every compiling unit supplied a proof for the selected edit.
The campaign skips its test execution and excludes it from the score.
With `--group-duplicates`, the campaign skips a proven duplicate after the same suites reach both edits and the representative receives a conclusive result.
The [duplicate measurement decision](adr/measure-one-representative-of-proven-duplicate-edits.md) describes how a suite that reads the active ID can distinguish the two executions.
`killed` means that a suite failed in a run where the mutant activated.
`survived` means that the mutant activated and every reaching suite passed.
`not reached` means that no suite evaluated the mutant's guard during the baseline.
`not activated` means that the guard never became true in the mutant's own runs, for example because a test cleared the environment or reachability varied between runs.
`timeout` means that a run exceeded its deadline, and `output limit` means that captured output exceeded its cap.

The results `not activated`, `timeout`, and `output limit` are inconclusive and count neither as killed nor as survived.
`ignored` marks a mutant that an in-source directive suppressed with its mandatory reason.
Reports list selected ignored mutants, and the score excludes them.
A failed or unstable baseline, a failed build, and an infrastructure error are campaign failures, not mutant results.
The record [classify unverifiable runs as inconclusive](adr/classify-unverifiable-runs-as-inconclusive.md) explains the inconclusive class.

When suites disagree about one mutant, the result follows the precedence `killed`, `timeout`, `output limit`, `not activated`, `survived`.
`survived` requires a passing run with an activation witness in every reaching suite.
A failing run without a witness doesn't count as `killed`, and the chain continues with the next suite.
The record [require an activation witness for conclusive results](adr/require-an-activation-witness-for-conclusive-results.md) explains the witness rule.

A run has a witness when the trace directory held the mutant's file after the run in which the mutant was active.
The verdict of one run follows its ending and its witness.
A failed run with a witness is `killed`, a run that timed out is `timeout`, and a run beyond the output cap is `output limit`, whatever the witness.
A passed or failed run without a witness is `not activated`, and a passed run with a witness is `survived`.
One `killed` verdict decides the mutant, also while another reaching suite has no run yet.
Otherwise a reaching suite without a run leaves the mutant undecided, and the classification names exactly the suites without a run, in ascending order.
A `timeout` in one suite beside a missing run in another thus stays undecided.
Once every reaching suite has its run, the precedence decides.
`Infector.Core.Result` holds this classification as a pure function, which never gives `ignored` and gives `not reached` only without a reaching suite.

The score is the number of `killed` mutants divided by the sum of `killed`, `survived`, and `not reached`.
The score over reached mutants divides `killed` by the sum of `killed` and `survived`.
A zero denominator yields the value `no data` and never a sentinel number.

The [score threshold](adr/compare-the-exact-mutation-score-with-a-minimum.md) applies to completed campaigns.
A single surviving or unreached mutant fails the default gate.
With `--min-score PCT`, compare the unrounded score with an inclusive percentage.
Let `a / b` be the percentage, `k` the number of kills, and `n` the denominator.
The gate passes when `100 * k * b >= a * n`.
Both products use arbitrary-precision integers.
For a zero denominator, keep the default outcome.
Changing the threshold leaves the journal, replay commands, and Stryker thresholds unchanged.

The exit status summarizes the campaign, and the statuses form one closed set that `Infector.Core.ExitStatus` names.
Status 0 means that the campaign completed, the gate passed, and nothing remained inconclusive.
A completed campaign without mutants exits with status 0, and so does a campaign of `killed` and `ignored` mutants alone.
Status 1 means that the completed campaign fell short of the score threshold.
Status 2 means that the campaign completed and the definitive results pass, but inconclusive results remain.
Status 3 means that the baseline failed or proved unstable, and status 4 means that the instrumented build failed.
Status 5 means an infrastructure error and status 64 means a usage error.
A reused record gives its pair the observation of its run, which `classifyMutant` decides as it decides a run's.
A campaign that measures every pair with the same threshold produces the same results and exit status.
A campaign that `SIGINT`, `SIGQUIT`, `SIGTERM`, or `SIGHUP` interrupts ends by that signal, which a shell reports as 128 plus the signal's number, and the next campaign resumes from the journal.
`SIGKILL` leaves no status of infector's own.

Every way the first campaign can fail before it has results is one constructor of `Infector.Core.CampaignFailure`.
A failed build exits with status 4, a failed baseline with status 3, and every other such failure with status 5.
No constructor holds a value of the environment.
Seven constructors hold text from the file system.
That text is the markers' lines, the messages of Cabal-syntax, the plugin's detail, or the JSON parser's message about the plan.
It can also be a name in a trace directory or in the capture directory.
One more holds the compiler id and the cabal-install version that `cabal path` printed.
Further failures name a plan that doesn't decode, a session that the protocol refuses, an environment without variables, and a run directory that already exists.
Others name a signal that ended cabal, a path that isn't Unicode or isn't absolute, and an answer of another count than 16 random bytes.
Others name a file that the interpreter can't read or can't write, and a suite that didn't start from its executable.
Each failure renders from `infector: ` on and names what failed and which file, suite, or mutant it concerns.
Every embedded path, source path, suite id, name, marker's line, compiler id, version, and detail goes through the one function `inertText` of `Infector.Core.InertText`.
It replaces each character of Unicode's general categories Cc, Cf, Zl, Zp, Cs, Co, or Cn by an escape that names its code point, such as `<U+0009>` for a tab.
A field that holds one line by nature, a path, a name, a suite id, or a marker's line, escapes its line feeds like the other characters.
No embedded text can thus forge a line.
Only multi-line detail, the plugin's detail and the message of Cabal-syntax, keeps its line feeds.
The rendering drops the detail's trailing line feeds, each non-empty continuation line starts with two spaces, and an empty one stays empty.
The rendering itself adds no line of spaces, and a detail line that holds only spaces keeps them behind the indentation.
The rendering of an unreadable package description names the first error's line, its column, and its message.
A usage error's argument goes through the same function with line feeds escaped, so its line stays one line.
The function takes a `String`, since a path or an argument may hold a lone surrogate, which a `Text` can't hold.
A value of `--plugin-unit-id` that isn't valid Unicode is a usage error of its own, which holds no value and names the option alone.

The adapter can't decide a mutant's result.
The mutant phase gives it a run to start and a continuation, and only `classifyMutant` inside the phase turns observations into statuses.
The adapter reaches `PhaseComplete` only by feeding an observation to each run's continuation and by passing each decision on.
Every status thus comes from the runs that the phase asked for.
The first campaign's report takes each suite's executable, working directory, and changes from its capture, and never its resolved environment.

## Reports

While a campaign runs, standard error shows its progress before the terminal report, one line for each event.
A campaign that names no plugin registration writes `infector: building the bundled plugin, or reusing its cached build`.
That line comes before the provision of the bundled plugin, whose first build for a compiler takes the longest.
Earlier lines can report a wait for the project lock, the output of a Cabal dry run, or an error reading the journal.
After cabal's test command, `infector: checking the build's mutants` starts the inspection of the build.
A campaign with a mutant to measure names the number of suites before its two baseline passes.
After them, it names each suite's longer baseline and its deadline, in ascending order of the suites' ids.
A suite whose larger baseline exceeds the [output cap](#output-cap) gets a second line with the bytes of that baseline and the cap.
The count line then names the selected mutants and those to measure.
It adds those that no suite reached and those proved equivalent only when there are any.
Each measured mutant then gets a line once the mutant phase decides its status.
That line holds the mutant's position among the measured mutants, its status, its location, and its id.
Its time runs from before this process's first run of the mutant to the mutant's decision.
A duplicate that `--group-duplicates` decides without a run gets its line with `0.0 s`, and so does a possible duplicate whose runs all come from the journal.
When the journal decides measured mutants, `infector: the journal decides 3 of the 45 mutants to measure` follows the count line.
Those mutants get no line of their own, and the positions of the others count on from their number.
When the journal's newest record has other shared inputs, a line names them, such as `infector: these inputs changed since the journal: tool, environment`.
A manifest records its source's hash and the plugin that wrote it, so an edit of a mutable source or another plugin also changes `manifests`.
Otherwise, a line names the suites whose executables differ from their records, such as `infector: the executable of 1 suite changed since the journal: layout:test:layout-test`.
That line also names each suite whose executable the campaign can't read, even after the line of changed inputs or without a journal.
It then says `changed since the journal or can't be read`, and each such suite gets `(can't be read)` after its id.
A time renders in seconds with one decimal, rounded half up.
`progressLine` of `Infector.Core.Report` renders each line.
The record [report each measured mutant while the campaign runs](adr/report-each-measured-mutant-while-the-campaign-runs.md) explains the choice of whole lines over a redrawn progress bar.

The terminal lists findings in source order with the change, the reaching suites, and a replay command.
For a surviving built-in replacement, a GHCi expression evaluates the original and replacement on the same Prelude values.
The expression uses Prelude names so it runs without the source module's imports.
For a prefix or infix comparison, a character or numeric literal can supply the equality boundary when GHC confirms the operand type.
With [`RebindableSyntax`](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/exts/rebindable_syntax.html), a character literal still supplies its character.
A number supplies a boundary when GHC resolves its conversion and any unary negation to the Prelude operations.
The right operand takes precedence when both operands supply a usable literal.
The terminal labels the example as generic when it has no usable literal.
A focused replay names the suite that detected the mutant and gives the paths to its captured output.
An inconclusive result names the suites whose runs produced that result and gives their output paths.

The first implementation of the native report writes the subset that the following paragraphs describe.
The end-to-end acceptance test reads every member of that subset apart from `cabal-search-paths` and `cabal-removed`.
Later fields join the subset without renaming or retyping any field in it, and a reader ignores every field that it doesn't name.
The keys use kebab-case, so the summary names each result's counter exactly as the result's status.

The top-level object carries `format` with the value `infector-report`, `format-number`, `baseline`, `suites`, `summary`, and `files`.
The format number is 5 if the report includes a reason for ignoring a mutant or a stale directive.
Otherwise the encoder uses 4 for a `pending` mutant, 3 for a skipped duplicate, and 2 for all other reports.
Each format retains the fields of earlier formats.
Each element of `suites` describes one test suite that the campaign selected, and its `id` is the suite's Cabal target, such as `layout:test:layout-test`.
Its `executable` is the absolute path of the suite executable, and its `working-directory` is the directory where cabal ran the suite.
Its `cabal-environment` object maps each variable that cabal added or changed to its value, so a user can run the suite outside cabal.
Cabal composes the value of some variables from segments of its own and from the inherited value.
The suite's `cabal-search-paths` object maps each such variable to the array of its value's items, and it's `{}` when cabal composed no variable.
An item is an object whose `kind` is `added` beside the added `segment`, `inherited-segment` beside the `index` of a segment of the inherited value counted from 0, or `inherited-value` alone for every inherited segment in order.
The platform's search-path separator joins the items.
The suite's `cabal-removed` array names the inherited variables that the suite didn't have under cabal, and it's `[]` when there are none.
On macOS, a `#!/bin/sh` hop in front of cabal strips the `DYLD_*` variables, so a user who runs the suite outside cabal unsets those names.
The array holds names only and never the value of an inherited variable.
Each changed variable has exactly one change, so a name appears in at most one of the three members.
Suites follow their ids, and the names in each object and in `cabal-removed` follow their ascending order.
The native report writes a path of the file system as text, character by character.

The `summary` object counts each status and records the campaign's exit status in `exit-code`.
The `score` object records kills as its numerator and killed, surviving, and unreached mutants as its denominator.
A report with no suite launches records `baseline` as `not-run`.
A completed measurement records `passed`.
The encoder derives the counters from the statuses of the listed mutants.
A completed campaign derives its exit code from the mutant statuses and the score threshold.
An interrupted campaign records 128 plus its signal's number, and its `summary` counts `pending`.
A request for a rejected candidate records exit code 64.
Each element of `files` names a mutable source file by its `path` relative to the project root and lists its `mutants` and `rejected` candidates.
A rejected candidate carries its operator, variant, span, reason, detail, and the available source text.
The `id` identifies the proposed edit when the compiler can reconstruct it.
Files follow their paths, a file without mutants stays listed with an empty array, and mutants follow the order of a manifest's mutants.
A mutant carries its `id`, `operator`, `variant`, `span`, `original`, `replacement`, and `status`.
When at least one suite runs the mutant, the `runs` object maps each executed suite's Cabal target to its verdict.
Suites skipped after detection have no entry.
An absent `runs` field means that the report contains no per-suite verdicts for the mutant.
The `variant` distinguishes the replacements that one operator offers at one site.
The `span` object holds `start-line`, `start-column`, `end-line`, and `end-column`, which count from 1 as GHC reports them, with the end column one past the last character.
The `status` field holds `killed`, `survived`, `not-reached`, `not-activated`, `timeout`, `output-limit`, `ignored`, `equivalent`, `duplicate`, or `pending`.
A skipped duplicate carries the representative ID in `duplicate-of`.
An ignored mutant carries its `ignore-reason` without any `runs`.
A file with stale directives lists their spans and reasons under `stale-directives`, in source order.

The file [`infector/fixtures/reports/example.json`](../infector/fixtures/reports/example.json) shows a whole report with two suites and three files.
A test keeps that file equal to the encoder's output for the example report that the test builds.

The Stryker report follows `mutation-testing-report-schema` with schema version `"2"`.
That schema defines the statuses `Killed`, `Survived`, `NoCoverage`, `CompileError`, `RuntimeError`, `Timeout`, `Ignored`, and `Pending`.
Its lines and UTF-16 columns start at 1 and have an exclusive end.
The native report uses GHC columns, which count code points and expand tabs to eight-column stops.
The viewer's display thresholds are 60 and 80.
infector maps `killed` to `Killed`, `survived` to `Survived`, `not reached` to `NoCoverage`, and `ignored` to `Ignored`.
The `statusReason` for a directive matches the native `ignore-reason`.
The `equivalent` status maps to `Ignored` with `statusReason` set to `equivalent`.
A duplicate maps to `Ignored` with the reason `Duplicate of ID`.
The three inconclusive results map to `RuntimeError` with the reason in `statusReason`.
A `pending` mutant of an interrupted campaign maps to `Pending`, and `mise run test:report-schema` validates an interrupted report beside a completed one.
Stryker counts its own `Timeout` as detected, so this mapping keeps the schema-side score equal to the native score.
The record [export the Stryker report schema](adr/export-the-stryker-report-schema.md) explains the mapping.

## Command-line surface

The supported command is `infector run [--mutate-package PACKAGE] [--suite NAME]... [--mutant ID] [--since REF] [--group-duplicates] [--timeout-factor X] [--timeout-floor SECONDS] [--jobs N] [--min-score PCT] [--fresh] [--report FORMAT=PATH]...`, with an optional pair of plugin overrides.
`infector --help`, `infector run -h`, and `infector help run` show the available options without opening a project.
`infector --version` prints `infector` and the version of the package on standard output and exits with status 0, also without a project.
`--fresh` takes no journaled run and starts another journal, and like `--group-duplicates`, it takes no value and may appear once.
`--jobs N` accepts a positive decimal count that fits in an `Int`.
It defaults to one, may occur once, and leaves [Cabal's own build limit](https://cabal.readthedocs.io/en/stable/cabal-project-description-file.html#cfg-field-jobs) unchanged.
The count never enters the journal's inputs.
`--min-score PCT` accepts one unsigned percentage from 0 to 100 inclusive.
Write one or more ASCII digits.
A fractional part starts with a period and requires at least one digit.
A sign, exponent, percent sign, or repeated option gives status 64 before a build.

`--timeout-factor X` accepts an unsigned decimal number of at least 1 and defaults to 3.
`--timeout-floor SECONDS` accepts an unsigned decimal number of seconds with at most six fractional digits and defaults to 5.
Write one or more ASCII digits for either value, and start a fractional part with a period and at least one digit.
A sign, an exponent, a unit, a factor below 1, a seventh fractional digit of the floor, or a repeated option gives status 64 before a build.
Neither value enters the journal's inputs.

`--report` accepts `json=PATH` for native JSON and `stryker=PATH` for a Stryker viewer.
Both formats record the source used to validate the manifest and the same mutant IDs.
When the two formats resolve to the same path, the CLI exits with status 64 before the build.
The CLI resolves every report destination before the plugin's provision and before every cabal command, and the directory of each destination must exist.
It resolves the destinations outside `dist-infector` first, so a run that such a destination ends makes nothing.
It then makes `dist-infector` when a destination lies directly in that directory, and resolves those destinations.
`--report json=dist-infector/report.json` thus works in a fresh checkout.
The CLI distinguishes the two cases by the spelling of the destination.
It makes the distinction before resolving `..` or symbolic links.
A destination that reaches or crosses `dist-infector` through `..`, a symbolic link, or another spelling of the working directory thus needs that directory to exist.
That holds also beside a destination directly in `dist-infector`, since the other spelling resolves before the make.
On macOS, an absolute destination below `/tmp` is such a spelling for a project there, since the working directory resolves to `/private/tmp`.
The check takes the directory's status alone and tests no permission of that directory.
The later write of the report needs write and search permission for that directory, and no read permission.
A destination in a missing directory ends the run with status 5 and the line `infector: can't resolve the report destination PATH`.
The make puts nothing into `dist-infector`, so a run that ends after it and before cabal or the campaign puts anything there leaves that directory empty.
The usage error of two formats at one path ends a run that way when one of the two destinations lies directly in `dist-infector`.
Two destinations outside `dist-infector` decide that usage error before the make, so such a run makes nothing.

`--mutate-package PACKAGE` limits mutable files to the chosen local Cabal package while running all local test suites unless `--suite` names some.
A second component compiling a selected file uses its canonical project-relative path and the same mutant ID.
`--suite NAME` takes a suite id and may occur more than once.
Cabal builds and captures every suite, and the baselines and the mutants' runs start the named suites alone.
An id that cabal's dry run lacks gives status 64 before the build for the tests, with a line that names it and lists the ids that exist.
The record [select suites after capturing every suite](adr/select-suites-after-capturing-every-suite.md) explains the order.
`--mutant` selects an ID in the current sources.
An ignored ID gives its reason without starting a test executable.
The printed replay command keeps the selected Cabal package, each `--suite`, and any explicit plugin registration.
It also repeats `--timeout-factor` and `--timeout-floor` with the spelling that the campaign got.
It runs the ID independently of the earlier Git comparison and accepts a fresh report destination.
Replaying a rejected ID writes the selected rejection to each native JSON report and returns exit code 64 with the compiler's reason.
`--since` compares the working tree with a Git commit and selects source spans that overlap added or modified lines.
The command resolves the revision before starting Cabal or removing a previous run.
New, untracked source files count as additions unless Git ignores them.
Combining the options selects their intersection.
The first argument names the command, and an option takes its value after `=` or as the next argument, whatever that argument looks like.
An explicit plugin registration requires both plugin options, and `--report` accepts repeated JSON destinations.
A relative plugin database resolves from the project root for every Cabal package.
When the directory name ends in whitespace, a trailing slash preserves the name as GHC parses `-package-db`.
An unknown option fails whether a value follows it or not, and a bare `--` is an unknown option too.
Each usage error has a constructor of its own and renders as one line that names the error and the offending argument.
The argument goes through `inertText` with line feeds escaped, so a steering character in it appears as an escape that names its code point.
A value of `--plugin-unit-id` that isn't valid Unicode fails on its own, and its line names the option and never the value.
The package database and a report's path stay as given, since a path needs no valid Unicode.

Cabal builds the bundled plugin offline with the project's compiler and reuses the completed registration.
The override pair supplies GHC's `-package-db` and `-plugin-package-id` arguments.
Rebuilding an override in place can change the plugin under its existing unit ID.
Use a fresh registration for the rebuilt plugin.

### Ignore directives

The [compiler resolves directives](adr/resolve-ignore-directives-in-the-compiler.md) in whole-line Haskell comments.

```haskell
-- infector:ignore-next [comparison-boundary] Callers rule out ties.
-- infector:ignore-binding The order of ties can vary.
```

Both commands require a nonblank reason.
An optional comma-separated list of operator IDs in brackets precedes the reason.
An empty list, a malformed filter or an unknown ID invalidates the whole directive.
GHC's lexer distinguishes a line comment from text in a string or a block comment.
A comment after code excludes nothing.

`ignore-next` skips blank lines and comments.
It covers edits that start on the next line of code.
A type signature counts as code.
`ignore-binding` covers the following binding in the renamed syntax tree.
Its scope includes every equation, guard, and local definition.
The plugin follows a single-name signature to a later binding of the same renamed name.
Place a comment directly before a pattern binding to cover the whole pattern.
An ambiguous signature leaves the directive without a match.
The plugin leaves uncertain targets active.

For each source, intersect the matched IDs of the same comment and reason across current manifests with the edits installed in every unit.
A compilation without a matching manifest prevents exclusion for its source.
A missing manifest alone never makes a directive stale.
An unknown interface prevents all exclusions.
Keep the switches and accept their traces in baselines, but exclude ignored IDs from proof checks, duplicate groups, and measurement.
When two or more directives apply, list distinct reasons in source order separated by ` | `.
The CLI reports a directive with no shared match as stale before running suites.
The test for staleness precedes selection by ID and changed lines.

## Verification strategy

### Repository gates

The repository's gates exist, and each one is a value defined once in the module `Infector.Policy.Gates` of the development package under `policy/`.
The developer command `repository-gates` and the policy test suites run those same values.
`repository-gates` accepts the commands `check`, `check-packages`, `staged`, `format`, `commit-message`, `test`, `e2e`, and `advisories`.
`check` runs every gate over its default targets.
Together those targets hold the sources and package descriptions of the development package and the two product packages, `.github/workflows`, and the Cabal project at the repository root.
The targets of `format-haskell` and `lint` also hold the three Haskell scripts outside the packages, `proof/Check.hs`, `docs/haddock-links.hs`, and `docs/haddock-driver.hs`.
`staged` runs the gates that check single files over the files it receives, and it skips every file below the fixture roots `policy/fixtures`, `infector/fixtures`, and `infector/plugin/fixtures`.
It never runs the `warnings` and `listed-test-suites` gates, whose verdicts depend on the whole project.
`format` runs Fourmolu and cabal-gild in their rewriting modes over the default targets of the two formatting gates, and it never rewrites a file below a fixture root.
`commit-message` runs the gate `commit-message` over the one message file that it receives, and no other command runs that gate.
A check of a gate runs a tool, or the developer command itself reads files and decides about their bytes.
It reads either one file, or a project file with the package descriptions in the directories that the project file names.
The findings of such a decision name the file.
`test` builds the targets of the fast suites in one cabal invocation and then runs each fast suite in a cabal invocation of its own, in the order of the list.
It keeps going after a failing suite, and a failed build runs no suite.
`e2e` does the same with the slow suites.
Cabal's output goes to standard error, and standard output holds a line for the build and a line for each suite with its result.
The status is 1 when the build or any suite failed.
The command takes the first `cabal` on the tool search path and runs every invocation in the repository root with standard input at its end.
Both of cabal's output streams get a duplicate of the command's own standard error.
A tool search path without `cabal` runs nothing, and the report names the build and every suite as not run.
On macOS arm64, `repository-gates test` took 87 seconds in a fresh build directory, after 8 seconds for the command's own build, and 56 seconds warm.
One test invocation of all the fast suites in a fresh build directory without a build first failed with Cabal-9341.
Cabal ran the plugin's pure suite before it had registered the plugin's library, which another listed suite needed.
A build of the listed targets first made that invocation pass, and so did one test invocation per suite without a build.
The build first keeps a failed build apart from a failed suite, and it ran faster from a cold build directory.
`mise run check` runs `repository-gates check`, checks the Rocq proofs, runs the fast suites, and validates the report schema.
`mise run test` runs `repository-gates test` over the fast suites, the contract suite of `infector` among them.
`mise run e2e` runs `repository-gates e2e` over the slow suites, the end-to-end policy suite and the acceptance suite of `infector`.
`mise run advisories` validates the lint restrictions for each advisory exception before running `repository-gates advisories`.
The end-to-end policy suite performs real Cabal builds and runs the compiled `repository-gates` as a separate process.
The Lefthook pre-commit hook runs `mise run check:staged` on the staged files.
The commit-msg hook runs `mise run check:commit-message` on the message file that git passes to it.
The pre-push hook runs `mise run check` and then `mise run e2e`.
The required GitHub check runs `mise run check:ci` on pull requests and merge groups.
It checks the tracked source files, workflows, report schema, and archive layout with standalone tools.
HLint enforces the global restrictions and the rules for pure core modules even where source files suppress hints.
The required job installs no GHC for an ordinary change, so the task restates the gates `format-haskell`, `format-cabal`, `lint`, `core-purity`, `workflow-syntax`, and `workflow-security` as a shell script.
A case of the suite `gates` runs that script in a scratch copy of the repository, where git tracks every file.
A stand-in for each tool records its command line.
The case fails when a run of the script and a run that the six gates plan over their default targets differ in the tool, an argument, or a file.
The script finds the stand-ins and the system utilities alone, so a tool that no gate starts ends it in failure.
Further cases fail when the script goes on after a failing tool and when the task holds a second command.
One more fails when a gate joins neither the six nor the gates that the compiled command alone runs.
The script names each configuration file below `$PWD`, so both sides start the same command lines over the tracked files.
Three differences stay.
The gates read the working tree where the script asks the index.
A gate refuses a missing target or an empty selection where the script goes on with the files that git lists.
The script stops at the first failing tool where the gates report each one.
The script takes the directories of the gates, so it no longer checks a source outside them.
Another case holds every Haskell source and package description of the packages below a default target of its gates.
That case skips the fixture roots and the links for the documentation.
The record [compare the runs of the required task with the gates](adr/compare-the-runs-of-the-required-task-with-the-gates.md) explains the comparison.
Changes to Cabal descriptions, project files, tools, or the policy package also run `mise run check:packages` and `mise run advisories` on GitHub.
The package check uses the same component dependency and test suite rules as `repository-gates check`.
The same changes then run `mise run test:gates`, the fast suite of the gates themselves.
The [local verification decision](adr/run-full-verification-locally.md) describes when contributors run `mise run check:local`.
The last task of `check:local`, `mise run test:core-mutations`, runs a self-mutation campaign outside the pull request checks.
Cabal builds the runner in `dist-newstyle/core-campaign`.
The runner instruments a separate copy of the `infector` package.
The campaign runs only `infector:test:infector-test` and measures at most two mutants at once.
The package includes the adapters, so a mutant that only an end-to-end test reaches still counts as `not-reached` in the native report.
The [first complete run](https://github.com/34dipity/infector/issues/80#issuecomment-8222839814) killed 883 of the 1,202 mutants that counted toward the score.
Rounding the measured 73.46% down to a whole percentage gives the 73% threshold.
The workflow `full-verification` runs `mise run check`, `mise run e2e`, and the tasks of `mise run test:compilers` on a hosted Linux runner.
It runs every week on `main` and on request for any ref, and no ruleset requires it.
The record [run full verification weekly on hosted Linux](adr/run-full-verification-weekly-on-hosted-linux.md) explains the schedule.
The suites `gates`, `gates-e2e`, and `infector-e2e` and the executable `check-distribution` fail a run whose pattern selects no test.
A pattern that joins alternatives by `||` at its top level fails when one of them selects none.
A task that names its tests by pattern thus fails after a rename, where tasty alone passes a run of 0 tests.
The record [write project automation in Haskell](adr/write-project-automation-in-haskell.md) explains why the gates are Haskell programs behind thin `mise` tasks.

`repository-gates check` runs ten gates in a fixed order.
`format-haskell` refuses a Haskell source that Fourmolu would reformat under `fourmolu.yaml`, and `format-cabal` refuses a package description that cabal-gild would lay out differently.
`lint` refuses any HLint finding under `.hlint.yaml`, and it runs HLint twice over the same files.
The second run passes `--show` and only the hints `Avoid restricted function` and `Avoid restricted module`, so a suppression in a source can't hide a restriction.
With HLint 3.10, an ignore comment, an ignore pragma, and a module annotation each hide a restriction from the first run, and the second run reports it.
A source whose only hint is one that HLint ignores by default, such as a redundant bracket, passes both runs.
Besides HLint's default hints, the file refuses `Numeric.readFloat`, `numberToRational`, and the module `Text.Read.Lex` by name, each with no exception.
The advisory `HSEC-2023-0007` names the two functions and gives `read` as its mitigation.
In the source of the pinned base, `numberToRational` has two callers.
`readFloatP` in the internal numeric module, which doesn't export it, calls it with no bound on the exponent.
`numberToRangedRational` in the lexer calls it only after its bound on the exponent, or for a number without an exponent.
The instances of `Read` convert through `numberToInteger` and `numberToRangedRational`, so the rule leaves the parsers of `Read` alone.
The rule acts on the files with the extension `.hs` below the default targets of `lint`.
Those targets are the sources and test suites of `policy` and of both packages of `infector`, and the three scripts outside the packages.
The fixtures stay outside it, and so would a literate source, a source of a preprocessor, or a `Setup.hs` beside a package description, none of which exists today.
A dependency that calls `readFloat` itself stays outside the rule, unless an advisory names that dependency.
`core-purity` applies the rules in `policy/core-purity.yaml` to modules under an `Infector/Core/` directory, in the same two runs.
Only the first run reports a parse error, so the gate keeps it.
The two restriction hints cover that file while it holds restrictions of functions and modules without `as:`, `importStyle:`, or `- extensions:`, as a comment at its restrictions states.
No gate holds that file to a closed form, though `guarded-ignores` holds its bytes to the rule of `.hlint.yaml`.
It refuses imports of effect modules such as `System.IO`, `Data.IORef`, and `Control.Exception`, and uses of `Prelude` IO actions such as `putStrLn` and `readFile`.
Outside the fixtures, the rule checks the library of `infector` below `infector/src`, whose first such module is `Infector.Core.ManifestFile`.
`ghc-free-components` reads the package descriptions of `infector` and `infector-plugin` with Cabal-syntax and decides about their direct dependencies.
The public library of `infector-plugin` bundles its internal library `ghc-api`, so an entry of either counts like an entry of `ghc`.
In `infector-plugin`, only `library ghc-api` and `test-suite infector-plugin-compile-test` may list `ghc`.
Only the public library and that suite may list `infector-plugin:ghc-api`.
Only that suite and `test-suite infector-e2e` of `infector` may list the public library.
In `infector`, no component may list `ghc` or `infector-plugin:ghc-api`, and no library, foreign library, or executable may list any library of `infector-plugin`.
Its test suites and benchmarks may list every other library of `infector-plugin`, which today is `protocol` alone.
The gate knows a component by its kind and its name together, so a benchmark named `infector-plugin-compile-test` gets no allowance.
A diagnostic line names the component by its stanza header and the forbidden entry, and each library that one entry names counts as an entry of its own.
The gate reads the named entries of the two descriptions alone, so it doesn't see a dependency on `ghc` through another package.
The verifier measured that the gate accepts a description in which a library of `infector` lists `ghc-exactprint`, `hint`, or an unknown local package.
That measurement didn't check whether those packages depend on `ghc`, and it built no third package.
The gate takes the union over conditional branches, and it refuses a description that it can't read or that names another package.
`listed-test-suites` reads `cabal.project`, the package directories that its field `packages` names, and the one package description in each of them.
The module `Infector.Policy.Suites` holds two lists of Cabal targets, the fast suites and the slow suites, each defined once.
Every `test-suite` stanza of the project's packages must be in exactly one of those lists, and every listed target must be such a stanza of a package with that name.
Neither list may be empty or name a target twice.
The gate refuses a glob, a package description, an absolute path, or a URL as an entry of `packages`, and it refuses the field `optional-packages`.
It also reads every local file that the project file imports, directly or through another import, each once by its canonical path, so a cycle of imports ends.
Neither `packages` nor `optional-packages` may stand inside a conditional section of the project file or anywhere in an imported file.
A conditional section is an `if`, an `elif`, or an `else` at any depth, and the project file counts as read, so an import back to it ends the walk.
The gate refuses an import that names a URL, which it can't read, and an imported file that doesn't exist.
Every package description below the project's directory must lie directly in a package directory that `cabal.project` names.
The rule never looks below the fixture roots, which the format command and `staged` also exempt.
Nor does it look into a directory named `dist-newstyle` or `dist-infector` at any depth, since such a directory holds build output.
A hidden directory, one whose name starts with a dot, stays outside at any depth as well.
Tools such as git keep copies there, which cabal never takes as packages.
The gate follows an import through a symbolic link, as cabal 3.16 does.
Like cabal, it reads the names of fields in any case and a project file that starts with a byte-order mark.
A test suite that no list names would run nowhere, so the gate refuses the family of defects of a forgotten suite, not just the one forgotten contract suite.
Two cases stay outside on purpose.
The gate never reads `cabal.project.local`, which the end-to-end fixtures need, and it can't tell when a benchmark or an executable serves as a test.
`warnings` builds the Cabal project at the repository root and refuses any build failure.
The project policy in `cabal/warnings.project` turns on every GHC warning except five and makes each one an error, so a warning fails that build.
Two of the five are the missed specialisations, since only a dependency can add the pragma that they ask for.
The gate also refuses a build that exits with status 0 and prints a diagnostic of the compiler.
GHC 9.14.1 prints a missed specialisation as an error under `-Werror` and still exits with status 0.
Such a diagnostic is a header with `: error:` or `: warning:` after the last word of the text before it, a source file with no span or a span.
The source file is a Haskell source, or the source of a preprocessor such as `.hsc`, `.chs`, `.x`, `.y`, `.ly`, `.cpphs`, or `.gc`.
The decision removes every terminal escape sequence first, since GHC with forced colours writes them inside the header, so a configuration that turns colours on hides no diagnostic.
GHC's placeholders `<no location info>` and `on the commandline` count as locations too, and a header may follow the text of another job on the same line when a space separates the two.
Each finding names the file, the line when the diagnostic has one, and the flags.
Cabal's progress, its own `Warning:` and `Error:` lines, a line of the linker, and the diagnostics of a C compiler have no such header, so the gate lets them pass.
The gate checks GHC diagnostics and misses C compiler diagnostics for the sources under `infector/cbits`.
It also misses a diagnostic header that the output of another job splits across lines.
It misses a header whose file touches text with a colon and no space between, such as `details):src/A.hs:3:5: error:`.
The text of an operating system command without a terminator hides a header the same way.
A message of GHC without such a header doesn't count either, and those four are what the rule misses after the colours and the preprocessors.
`workflow-syntax` refuses any actionlint finding in a workflow file, with actionlint's shellcheck and pyflakes integrations turned off.
`workflow-security` runs zizmor in offline mode with its default audits and refuses every finding it reports.
`guarded-ignores` holds `.hlint.yaml` to the closed list of ignores in the module `Infector.Policy.GuardedIgnores`.
Each entry of the list is an ignore: an advisory, a package, a reason, and the restrictions that keep the reason true.
The list is the one definition of an ignore, and the advisory command reads it.
`.hlint.yaml` must restrict every name that a listed ignore names.
The gate first holds every byte of the file to a line feed or printable ASCII from the space to the tilde.
A finding of another byte names its line, one more than the number of line feeds before the byte.
The gate then splits the file at line feeds and matches each line to one of a few exact forms, with nothing stripped.
A blank line holds no byte, a comment holds `#` in column 0, and the indentation is the one that the repository's file uses.
One space follows each dash and each colon, an inline list reads `[a, b]` with no padding, and no line ends in a space.
A function's name matches `[a-z_][A-Za-z0-9_']*`, and a module's name joins components that match `[A-Z][A-Za-z0-9_']*` with dots.
Each entry holds a name and `within: []` exactly once, and a message starts with an ASCII letter or digit on the line of its key.
Any other line is a finding with its number, so an item `- ignore:` or `- arguments:`, a second entry for a name without `within`, or a flow map can't weaken a restriction unseen.
An item without an entry is a finding, and so is a key before the first entry of an item.
A name line counts only directly below `- name:` alone or below another name line, and only comment and blank lines may stand between.
A name that YAML reads as another type, such as `on`, passes the gate, and so does a message that YAML can't read as text.
HLint then can't read the file, and `lint` fails.
The gate holds `policy/core-purity.yaml` to the same rule of bytes, but not to the forms.
A name in a comment doesn't count, and the developer command decides the file itself, offline.

`advisories` matches the pinned dependencies with a local copy of the published advisories.
`check` never runs it, since its verdict changes whenever a new advisory appears.
It runs five steps with the scanner `osv-scanner` and names the result of each on standard output.
The pin step reads the line `osv-scanner = "VERSION"` in the table `tools` of `mise.toml`, whose version must be exact, and any other form of the line counts as no pin.
The scanner's answer to `--version --offline` must name that version.
Without a pin, the command fails at the pin step and never starts the scanner.
The refresh step scans the rejecting fixture with `--download-offline-databases`.
The download fetches the whole database of the ecosystem into `dist-newstyle/advisories` below the repository root, never into the home directory.
The control step scans the same fixture without the download and must find `HSEC-2023-0004` with status 1, or else nobody can trust the database.
The fixture's directory holds an `osv-scanner.toml` that ignores that advisory, so every control shows that `--config /dev/null` replaces a configuration beside the scanned file.
The control reads its JSON with the decoder of the scan step, so JSON that the decoder refuses fails the control, even when its text holds the advisory.
The advisory may sit on any package of the control's scan.
The scan step reads `cabal.project.freeze` and decides from the findings in the scanner's JSON, not from the status alone.
Status 0 or 1 makes it read the JSON, any other status means that the scan couldn't run, and the step fails when the status and the findings disagree.
A finding counts as ignored only if an entry of the policy list names its advisory and its package, and the finding has no fixed release for its own package.
The step passes when the list ignores every finding and every ignore matches a finding, and it names each ignored finding with its version.
Otherwise it names each finding outside the list, each ignore that matches no finding, and each ignore whose finding has a fixed release.
The list applies to the repository's scan alone, so it ignores `HSEC-2023-0007` on base, and the same advisory on another package still fails.
The count step compares the packages of the scan with the pins of the freeze file, so a line that the scanner's extractor skips can't hide a package.
Every run of the scanner passes `--offline`, the query of the version included, so no request names a dependency of the project.
The scanner refuses `--offline` before `--version` but accepts it after, so a later version that refuses that order too fails the pin step and runs nothing more.
Every scan also passes `--config /dev/null`, since the scanner loads an `osv-scanner.toml` beside a scanned file by itself and keys its ignores by the advisory alone.
A failed pin runs nothing more, a failed refresh still runs the control, and a failed control runs neither the scan nor the count.
A scan that couldn't run leaves the count out, and the status is 1 when any step failed or didn't run.
The command has limits.
The path `/dev/null` exists on POSIX systems alone.
The scan reads `cabal.project.freeze` alone, so the freeze files of the other supported compilers pass unread.
The freeze file holds no tool that `mise.toml` pins, so the scan never matches an advisory on cabal-install.
It matches an advisory on the compiler only when the advisory names the package `ghc`, which the freeze file pins for the plugin.
Nor does it match an advisory on a library of the operating system that a package links.
The verdict is only as fresh as the last refresh, and the refresh needs the network.
The record [scan the freeze file offline with osv-scanner](adr/scan-the-freeze-file-offline-with-osv-scanner.md) compares the other scanners.

The rule for commit messages ignores comment lines and everything from git's scissors line on.
The subject must be nonempty and at most 72 code points long, and it must have the form of Conventional Commits.
Its type is one of `build`, `chore`, `ci`, `docs`, `feat`, `fix`, `perf`, `refactor`, `revert`, `style`, and `test`.
An optional scope of lowercase letters, digits, and hyphens in parentheses and an optional `!` follow, then a colon, one space, and a nonempty description.
A second line, if any, must be empty, and each broken rule gives a line of its own.
Comment lines are the lines that start with `#`, whatever `core.commentChar` says, and a message whose first line is empty has an empty subject.
A subject that git writes for a merge passes without any further check.
Such a subject starts with `Merge branch `, `Merge remote-tracking branch `, `Merge tag `, `Merge commit `, or `Merge pull request `.
A subject of a commit for autosquash passes the same way, because the commit that it squashes into carries the checked message.
It starts with the word `fixup`, `squash`, or `amend`, an exclamation mark, and a space.
Only those prefixes count, so a subject that merely starts with the word Merge gets no exemption.
Git's default subject of a revert gets none either, so a revert takes the type `revert`.
The hook checks only new commits, and the history before it holds six subjects longer than 72 code points.

Each gate has rejected and accepted fixtures under `policy/fixtures`, and the policy suites run them through the same gate value that the developer command runs.
A gate must refuse each rejected fixture with a diagnostic that names the offending file, and it must accept each accepted fixture.
The fast suite runs the fixtures of the eight gates that check single files and of `listed-test-suites`, which needs no build.
It also runs a gate of its own that decides about a file's bytes at a relative and at an absolute path.
It runs the rule for commit messages on a table of messages, and the gate for commit messages on message files.
It applies both decisions that the developer command computes to bytes alone as well, so no fragment of their diagnostics can come from a path.
The end-to-end policy suite runs the `warnings` fixtures, because each of them needs a real build.
One of them misses a specialisation under its own flags alone and exits with status 0, so it still does after the project's policy excludes that warning.
The fast suite runs the decision over the recorded outputs of real builds below `policy/fixtures/compiler-diagnostics`, with their machine paths replaced.
They hold the clean build of the whole project, the error of a missed specialisation in the project and in a small package, and warnings with and without a line.
A missing tool, a missing target, and empty coverage are rejections, never passes, and the fast suite tests all three refusals.
Empty coverage means that no target holds a file that the gate covers.
The end-to-end policy suite also runs the compiled `repository-gates` on scratch copies of the files that the gates read.
It checks that `check` accepts an unmodified copy, that `staged` names each rejected gate and file, and that `format` repairs a formatting defect without changing any fixture.
It runs `test` in a fresh copy, where every fast suite must pass, and again after it removes a fixture that the fast policy suite needs.
The second run must name that suite as failed and every other suite as passed.
Two more cases put a stand-in `cabal` first on the search path of `test`, in a scratch root with the repository's root files.
The stand-in records each command line in that root, ends with status 0, and fails the build when a case asks for it.
The build must come first and name every fast suite, and then each suite must get a test invocation of its own.
After a failed build no suite may run, and the report must say that the build failed.
The fast suite runs the steps of `advisories` over recorded JSON of offline scans below `policy/fixtures/advisories`, with an abstract runner in place of the scanner.
The scans come from synthetic freeze files with `--config /dev/null`, never from the repository's freeze file.
The end-to-end policy suite runs `advisories` with a stand-in `osv-scanner` that records each run with its arguments and the variable that names the database.
Every run must pass `--offline`, every scan `--config /dev/null`, the runs must come in order, and the database must lie below the scratch root.
The stand-in ends any scan without that configuration with status 97.
The suite gives the command a synthetic value of the database's variable, which the adapter must replace.
No record thus shows a value of the environment that runs the suite.
Without a pin, or with another version on the search path, nothing may run after the query of the version.
Fixtures that hide a restriction from `lint` must fail it with the real HLint, and a source with a redundant bracket alone must pass it.
They hide `readFloat` behind an ignore comment, an ignore pragma, a module annotation, a comment that ignores every hint, an annotation of the definition, and a comment that names the definition.
One more hides an import of `Text.Read.Lex` behind an ignore comment.
A core module with a suppressed effect import, one with a suppressed `putStrLn`, and one with a parse error must fail `core-purity`.
A positive control runs the real HLint with the repository's `.hlint.yaml` over one probe module for each guard of the closed list of ignored advisories.
Each probe uses one guarded function, qualified in every second probe, or imports one guarded module.
HLint must report exactly one restriction hint of the guard's kind for each probe.
A hint counts by its header, the line that starts with the probe's path and ends with the hint's name.
A configuration whose messages name the hint must still give one hint for each probe.
One that lacks the guard of `readFloat` must give no hint for its probes and one for each other probe, even when another entry's message names the hint.
Three configurations that `guarded-ignores` accepts and HLint can't read must make `lint` refuse a source with no hint, with HLint's failure to read the file.
They hold an entry for the name `on`, an entry for the name `null`, and a message that ends in a colon.
The same run accepts that source under a configuration of the closed form.
It runs `commit-message` on a message file in a scratch directory that holds the files of the repository root.
It doesn't drive the Lefthook job, because Lefthook isn't one of the repository's pinned tools.
The job's mise task would also need a trusted mise configuration in the scratch directory.

### End-to-end acceptance test

The suite `infector-e2e` of the package `infector` holds the acceptance test of one campaign.
It copies the fixture `infector/fixtures/e2e/plain/` to a fresh temporary directory and runs the built `infector` executable there once.
The fixture's library holds three plus signs in three functions.
Its suite detects the swap to minus in the first, evaluates the second without noticing the swap, and never calls the third.
The suite depends on `infector-plugin`, so cabal builds and registers the plugin before the suite runs.
Starting at the running executable, the test searches its parent directories for `cache/plan.json`.
It checks that the plan lists the executable as the local `infector-e2e` suite and reads the plugin's unit ID from the same plan.
It passes that unit id and the package database `packagedb/<compiler-id>` of the build directory to `infector run`.
A logging stand-in named `cabal` comes first on the search path of the run, and it records each invocation before it runs the real cabal.

The test expects exit status 1 and the results `killed`, `survived`, and `not-reached` for the three plus signs in the report.
It expects no changed file outside `dist-infector` and exactly one cabal invocation in the copy, which carries the plugin flags and the test wrapper.
It also runs the reported suite executable with the recorded directory and environment.
That executable must fail with the killed mutant's id in `INFECTOR_ACTIVE` and pass without it.

### The model world

The campaign program runs at unit speed in a model world that the unit suite holds, and the world is a model rather than a list of canned answers.
It holds files with their bytes, directories, symbolic links, unreadable files, the environment, a queue of random bytes, the executable's path, and a log of every request.
It answers each request from its state, keyed by the request's own arguments.
A request that it can't answer, such as a read of a path that no scenario put there, fails the test.
It checks what each request assumes at the moment of the request.
At the cabal request, the session file named in `-fplugin-opt` must hold the session's bytes, and the capture directory of `INFECTOR_CAPTURE_DIR` must exist and be empty.
At a suite request, the trace directory of `INFECTOR_TRACE` must exist, be empty, and equal the run's own trace directory, and no earlier run may have used it.
The run's arguments and working directory must equal those that cabal ran the suite with, and the directory of each output file must exist.
A missing working directory and an output file that the world can't create answer that the suite didn't start.
A write needs its directory, and a write onto a directory answers false and leaves the directory unchanged.
A new directory needs its parent, and a listed directory must exist.
A removal of runs needs the runs directory, takes each named entry whatever its kind, and leaves a link's target.
An append needs its directory, appends to a regular file or creates a missing one, and answers false for a directory or an unwritable path.
The world gives a scenario's random bytes unchanged, whatever their count.
`interruptAfter` answers at most a given number of requests and gives the world at that stop, which stands for a process that `SIGKILL` ended after its last answered request.
The world's cabal changes the environment that it gets as cabal would, with an added variable, a prepended search-path segment, and a removed variable.
It calls the real wrapper's decision for each suite with that environment and puts what the decision says into the capture directory.
It also puts the plan and the manifests, which the scenario builds with the library's own encoders, below the build directory of `--builddir`.
A salt, an inherited list, or a snapshot that doesn't fit thus fails at unit speed.
The world's suites answer from a table by suite and by `INFECTOR_ACTIVE`, with the names that they leave in the trace directory and their ending.

A wrong program that canned answers would miss fails there.
A program that reused one trace directory for two runs fails at the second run's request.
The world refuses a trace directory that an earlier run used, also an empty one.
Canned endings would answer that request as if nothing were wrong.

The contract suite checks the interpreter itself on real temporary trees with real processes, and its cases follow the world's branches.
Each test works in a fresh root, and every path that a request names sits at least two levels below it.
The tests never perform the four requests that read the process's own state inside the test's process, since those would read or change that process's state.
Suite stand-ins are shell scripts that only check, take synthetic expectations, and give their verdict by their exit status.
Each wait for a stand-in has a bound of two minutes.
The test's own standard input is a pipe that stays open while the run checks its standard input.
One process-wide lock covers every start of a child process and every swap of that standard input, so test threads can't interleave them.
A hard link to the old file shows that an atomic write replaces the file by a rename.

The world resolves `.` and `..` segments lexically before it follows links, so source directories such as `.`, `./src`, and `../shared` work in it as on a real file system.
A scenario pins a library with those three source directories, whose canonical paths make the session.
The world's cabal starts each suite as the real cabal does, spelled with `/./` after the package's directory, and the plan keeps the plain `bin-file`.
The world counts a suite's run and its acts by the lexical path, and scenarios pin cabal's spelling in every run and in the report.
A scenario with a `bin-file` that links to the executable pins the match by canonical path, since no lexical rule makes the two paths one.
The world is stricter than the interpreter in a few places, and it refuses what the interpreter answers there.
It refuses a read of a path that no scenario prepared, and the real request answers nothing for a missing path or a dangling link.
It refuses the size of an output file that no suite run wrote, and the real request counts such a file as none.
It refuses a write and a suite's output below a missing directory, since the program must make that directory first.
The real requests answer false and that the suite didn't start.
It refuses a link in the middle of a path, as in a directory made, listed, or checked below a link, and the real requests follow the link.
When a link is the last part of a listed or checked directory's path, the world answers an empty list or set instead.
The real requests answer for the link's target there.
A correct program does make such requests when `dist-infector` is a link, so no scenario covers a linked `dist-infector`, and only the interpreter's contract covers links inside paths.
A walk of a named link to a directory goes through the target in both, and a new directory where any entry exists answers false in both.

What the stand-ins can't check stays open.
A umask of 077 gives a temporary file's bits and a plain creation's bits alike.
The test of the permission bits can't tell the two apart then.
The superuser reads and lists everything, so the cases of a missing read permission run only for another user.
The four requests that read the process's own state have no test inside the suite's process, only through whole runs.

Whole runs of `infector run` through the executable pin the wiring on a simulated project in a fresh temporary tree.
One helper is the only way that the contract suite starts `infector run`.
It refuses a working directory less than two levels below the per-test root.
It checks the directory as given and again after its links.
It gives the process exactly the stated environment, the process lock, and a deadline.
Its standard input is a regular file with a known line, and the cabal stand-in fails when it can read a byte of its own standard input.
A cabal that inherits infector's standard input thus fails every whole run.
The suite stand-ins write only into a trace directory and a log inside the per-test root, and they fail with their own status otherwise.
The test computes what cabal would leave, and a cabal stand-in on a search path of per-test directories copies that tree below `--builddir`.
Before that, the stand-in replays every precondition that the model world checks for cabal and calls the real wrapper for each suite.
It changes the environment as cabal does, and it removes the names that its own shell adds, `OLDPWD` included after its `cd`, before it calls the wrapper.
It spells each suite's executable as the real cabal does, with `/./` after the package's directory, while the plan keeps the plain `bin-file`.
The suite stand-ins act by `INFECTOR_ACTIVE`, record each value that they get, and check the replayed environment.
Each suite stand-in first checks that its own name is exactly cabal's spelling, and it fails with its own status otherwise.
The runs pin the report of three statuses, two suites with a not-activated mutant, and no leak of a marker with a positive control.
Others pin seventeen failures, a start through links with a repeated name, a second run with `--fresh`, and cabal's output on infector's standard error.
Ten of those failures pin the check of the report destinations and the relayed standard error of each failed helper.
The project of the missing directory holds a `cabal.project`, so the run shows that the check comes before cabal's dry run.
A Stryker destination in `dist-infector` beside a refused native one shows that such a run makes no directory.
A destination spelled through `..` into `dist-infector` ends its run the same way beside one directly in that directory, also where both name one file.
The same check covers a path that crosses `dist-infector` through `..` to a file outside the directory.
Both formats at one file directly in `dist-infector` end with the usage error and leave that directory empty.
The failed build of the plugin writes more standard error than a pipe holds, and so does a Git stand-in that ends with 0.
Further tests check that the progress line appears before the bundled plugin build starts.
They cover a diff with non-ASCII bytes under `LANG=C`.
They also check that infector suppresses standard error from `cabal path`, Git, `ghc --info`, and `ghc-pkg` when each command exits with status 0.
One run writes its report to `dist-infector/report.json` in a project without a workspace, and another completes with a Stryker report there as its one report.
Tests send `SIGKILL` to infector alone during a Git query, a build, a baseline, and a mutant's run.
A stand-in announces its start through a named pipe, so the test can send the signal without relying on a clock.
The test waits for the stand-in's group to end before it releases the stand-in.
Others start infector as the leader of a process group and send each interrupting signal to infector alone and to that group.
They interrupt the wait for the project's lock, cabal's build, a baseline, a mutant's run, and the time between two runs of mutants.
A held stand-in and two children of its own keep a liveness pipe open, so the pipe's end shows that the stand-in's whole group ended.
Only one of those children reads the pipe that releases them, since a second reader of a named pipe on macOS once stayed blocked after the pipe's end.
The campaign of a held run has a deadline floor of an hour, so a delay of the host can't turn that run into a timeout.
Between two runs, the test fills infector's standard error, so infector waits to write the first run's line after its record reached the journal.
The test connects standard error to one end of an `AF_UNIX` stream socket pair.
It writes in nonblocking mode until even one byte would block and restores blocking mode before releasing the held suite.
The next write waits for a read on both macOS and Linux, regardless of the socket buffer size.
GHC's runtime runs a signal's Haskell handler only some time after the signal arrived, so infector may start the next run before the record holds the signal.
The next run's stand-in thus waits as well, and the record then ends that run.
Each run must end by its signal with the core's lines and keep the journal's records of the runs before the signal.
Its standard error must reach its end, which shows that no process still writes to it.
The same command then completes with the report of a campaign that nothing interrupted.
Further runs pin a second signal, both reports with `pending` mutants, and a signal after the last run.
The second signal follows a termination signal, whose default action would end infector before the held group, so the group's end shows that infector recorded the first signal.
It comes a second or more after the group's end and ends infector at once.
The test drains infector's standard error only after infector ended.
An earlier drain could let infector end by the first signal before the second signal's handler ran.
A signal after the last run lets infector write the lines and the report of a completed campaign, and infector then ends by that signal.
Two runs hold a cabal stand-in whose entire group ignores `SIGTERM`.
Both wait for the group's pipe to close after the first signal.
One run fills infector's standard error before sending the first signal.
Infector then waits to write its interruption message, and a second signal ends it.
A separate test runs the interpreter's `RunCabal` request in a process whose search path names only the stand-in's directory.
The test holds the supervisor's clock still until the stand-in records `SIGTERM`.
It checks that the group survives until a nanosecond before the grace ends and that the supervisor ends the group at two seconds.
The marker holds one line after the group ends.
A Git stand-in leaves a process of another group holding its output, and infector still ends at the first signal.
A plugin's build whose unfinished attempt resists its removal still ends by the signal that interrupted it.
Other runs pin a hang-up and a termination signal that infector started with ignored, and a campaign that started with `SIGCHLD` ignored.
On macOS that run passed without the reset as well, since macOS gives an ignored `SIGCHLD` its default action at the exec.
Only a run on Linux can thus show the reset.
The contract of the supervisor pins the same three endings, and a suite whose group ignores `SIGTERM` still ends at once.
On a clock that the test sets, it also pins cabal's grace of two seconds and the second that makes a signal the same interruption.
The same contract pins the twentieth of a second of a late record there, and the contract of a suite's run pins the deadline.
A process outside a compiler's group may hold the compiler's output, and the contract pins that the wait still ends at the record.
That process's next write then fails.
The exact report of the first whole run checks the expectation that parent and wrapper hold the same `__CF_USER_TEXT_ENCODING`, since the name would otherwise appear among cabal's changes.

What the whole runs can't check stays open.
No whole run pins the descriptors of cabal, only those of a suite inside the interpreter's contract.
Cabal starts through the suite's own helper, so the suite's pins cover that code for cabal as well.
No test interrupts `ReadProjectCompiler`.
It waits through the same supervisor, which the interpreter's contract pins for a package tool and for a building child.
No test runs infector as process 1, so only the unit tests of `processEnd` pin its status there.
A working directory and an executable path that skip canonicalization pass the whole runs on macOS, since the system calls there already give the physical path.
In the verifier's gate, the real cabal changed no search path.
A search path composed from an added segment and the inherited value thus reaches the real wrapper only through the cabal stand-in of the whole runs.

The acceptance test runs the real cabal on a fixture, and the verifier's gate ran a campaign with the real cabal and plugin under `env -i`.
The acceptance test also searches its campaign's outputs for a marker variable and a marker segment of the search path, with a positive control.

### Product verification

The rest of this section describes the verification of the plugin and of the `infector` executable.
The plugin embeds the operators that the section [Operators](#operators) lists.
The compile suite compares the active mutations with independently compiled source changes at `-O0` and `-O1`.
The gates already cover the sources of the product packages.
`mise run check` already runs the fast suite `infector-plugin-test`, which tests the `protocol` library.
That suite also holds the tests of the column mapping.
They check the positions that GHC reported for experiment 8's files, spans at the edges of lines and files, and positions that don't exist.
Two properties compare the mapping with a model of GHC's position rule that the tests hold.
The `test` task, and with it `mise run check`, also runs the compile suite `infector-plugin-compile-test` with the harness that the next paragraph describes.
Its harness tests compile, link, and run a fixture without the plugin, capture a type error with its code and location, and show how a fatal plugin error surfaces.
In those tests, a `ProgramError` that a plugin throws in `typeCheckResultAction` made GHC log an error without a location, and `load` returned `Failed`.
A `CmdLineError` that a plugin throws in `driverPlugin` escaped `load`, and the harness reports it as a failed compilation whose last message is an error without a location.
GHC 9.12 and 9.14 run a static plugin's `driverPlugin` when a session loads its targets.
GHC 9.10 runs it only when it also loads a plugin that `-fplugin` or `-fplugin-library` names, and a campaign passes one of those flags.
Under GHC 9.10, `Harness.StaticPlugins` runs the static plugins' `driverPlugin` itself before `load`, inside the same handler.
Further harness tests register a helper plugin before the plugin, copy a fixture into a session's workspace, and change a source file after GHC hashed it.
Another links an executable with the plugin and runs it with exactly the environment that the test gives it.
A session can also ask GHC to write each module's simplified Core to a file, which the harness reads back.
Its plugin tests cover the manifest of a mutable module at `-O0` and `-O1`, module identity by real path, the atomic write of a manifest, and the fatal failures.
They also cover the recompilation fingerprint, later sessions over an earlier session's output, the Core Lint canary, and the plugin identity.
The harness observes the run of a linked program with a deadline, as a finished run or as a run past its deadline.
A finished run holds its exit code and the bytes of both streams.
The deadline covers the reading of both streams, so a process that the child started and that holds a stream open makes the run pass its deadline.
When the deadline passes, it ends the child and waits for it, and its oracle names the first difference of two observations.
A run past its deadline differs from every observation, another such run included.
The oracle compares each stream's bytes apart, so it can't tell the order between writes to the two streams.
The fixture `fixtures/switch/reported` reports each value, or the exception that rendering it throws by its type, with the message of an `ErrorCall` alone.
A report forces every character of its line before it prints, so a rendered text whose one character throws gives that exception.
An error call whose message throws gives its type alone.
Its lines thus hold no source position, and two plain builds in workspaces with other unit ids and source paths print the same lines.
The fast plugin suite tests `patchSpan`, which puts a replacement text at a span of a source with the column rule of `spanText`.

The fast suite `infector-test` of the package `infector` tests the manifest reader, and the `test` task runs it beside the other fast suites.
The fast plugin suite holds the tests of the three parsers in `protocol` that the reader needs.
The parser of a session digest is to agree with `parseDigest` on every text, and each parser of a reason code is to invert its renderer and refuse any other text.
A table there pins the code of each of the 15 rejection reasons and the 6 skip reasons, because manifests carry those codes as wire format.
The suite compiles `FixedSeed` and `Generators` from the plugin's test sources and reads the golden manifest from `infector/plugin/fixtures/contract/`.
It expects the golden manifest to read as a manifest that the encoder writes as the golden's bytes.
It expects the encoding of an internal error to read as that manifest with its detail.
Each refused variant derives from the golden's bytes or from the encoder's output, so no test spells out a whole manifest.
At the first step, the golden cut in half and a word in Latin-1 inside a string fail as malformed JSON.
At the second, schema 6 fails with the number kept, while a missing schema, the string `"1"` as the schema, and an array around the golden fail without a number.
Schema 5 requires `ignore-directives` for an instrumented module and preserves compatible proof inputs.
At the third, the failure names the member for a missing occurrence count, occurrences as a string, and a digest in uppercase.
It names the member for a span that ends before it starts, an unknown status, and an unknown reason of a rejected candidate or a skipped region as well.
The same holds for an absolute source path, an operator id in mixed case, and an empty declaration path.
A source, a declaration path, and a unit of another JSON type complete those cases, so each defect of the reader's contract has a test.
At the fourth, reordered members, an added member, another valid mutant id, and swapped mutants fail as non-canonical encodings.
An extra or a missing final line feed, occurrences written as `2.0`, and collections beside an internal error fail the same way.
Each such failure must give the offset of the first byte where the variant and the encoder's bytes differ.
Two cases check the order of the steps.
Schema 6 beside an unknown status fails at the schema, and an invalid digest in reordered members fails at the member.
Further tests pin outcomes that the contract leaves to the implementation.
A mutant id in uppercase fails at that id, before the comparison with the derived id.
A replacement of `null`, occurrences with a fraction, and occurrences with an exponent beyond the range of `Int` fail with the wrong JSON type.
A span without a position, a missing collection, and an internal error without its detail fail as missing members at their paths.
A member that occurs twice fails in both orders, because aeson keeps the first value and either the member step or the comparison refuses the bytes.
A UTF-8 byte order mark fails as malformed JSON, since aeson 2.3.3 doesn't skip it.
A leading space and schema written as `1.0` fail as non-canonical encodings.
Two properties read the encodings of generated manifests.
The equality of manifests compares collections in order, while the encoder sorts them, so the first property compares encodings for collections in any order.
The second generates collections in which each start line exceeds the one before, so the encoder keeps their order, and it expects the generated manifest itself.

The same suite holds the tests of the build plan reader, the mutable sources, and the arguments of the cabal invocation.
The plan reader reads two real plans from `infector/fixtures/build-plans/` with their paths replaced by neutral ones such as `/work/layout`.
One is the plan that cabal wrote for the plain end-to-end fixture.
The other holds units of experiment 3, the Custom package among them.
Two of its units come from the store.
Small documents with one fault each pin every refusal, and others pin what the reader ignores or lets go missing.
The queries run on plans that the tests build, so each test of a query depends on that query alone and not on the reader.
The tests of `owningUnit` cover absolute and relative paths both ways, the `dist-dir` `/`, a doubled `/`, and ties.
A `null` in an optional member fails with the wrong JSON type at the member's path.
The mutable sources read eleven small package descriptions from `infector/fixtures/package-descriptions/` and the plain fixture's description.
Their decision runs on the sources that the tests build, with a set of existing paths.
It pins the search of the directories first and the order of `.hs` before `.lhs` within a directory, and each reason for a left-out module.
Further tests pin the main files of a branch, a nested branch included, and the decision of a main file by existence first and then by its suffix.
Others pin a signature that only a branch lists, one path for a module that two components list, and a directory's spelling in its paths.
The arguments of the cabal invocation have one exact vector and two properties over generated paths with spaces and characters beyond ASCII.
Pins cover a main file's suffix as the end of its `main-is`, and the empty `dist-dir` as the relative path without components.

The same suite holds the tests of the result model, the exit status, and the native report.
Eight examples pin the verdict of each pair of a run's ending and witness.
Examples pin each pair of the precedence with the stronger verdict on either suite, a mutant without a reaching suite, and a killing run beside a missing run.
Others pin the undecided result with exactly the suites without a run, in ascending order.
Properties over generated runs state when a mutant is `killed`, `survived`, or undecided, and that a decided result never changes when a missing run arrives.
Another property states that the result is `not reached` exactly without a reaching suite and never `ignored`.
Each property requires a share of its interesting cases with `cover`.
Two properties pin the counters of the summary.
A table pins the code of each exit status, and examples and a property pin the status of a completed campaign.
The encoder of the native report must reproduce the golden file `infector/fixtures/reports/example.json`.
A person wrote that file by hand from the format's rules, and `md5` over the netstrings of each key gave the ids.
A property parses the encodings of generated reports with aeson and compares them with an oracle that builds the expected value from the report's fields.
Another compares each mutant's key members with the manifest's encoding place by place, and a third ties the summary's keys to the rendered statuses.
A fourth checks that each member of a suite's environment lists exactly the names whose change that member holds.
Examples pin the order of suites, variables, files, and mutants, and the exact encodings of empty collections and of a report without mutants.

The same suite holds the tests of the capture's pure half, and every environment in them is synthetic.
They pin the salt's bytes and its strict parser and the run id's own role.
They pin fingerprints that depend on the salt, the role, and every character, also a lone surrogate.
They pin the plain splitting into segments, the snapshot without names of infector, the inherited list with its strict parser, and the three variables of cabal's environment.
Examples pin the observation around repeated and empty segments, removal by fingerprint, the refusal of a lone surrogate bound for the disk, and both limits of the per-name rule.
Others pin the resolution and each of its refusals, a contradictory removal included.
Properties run the whole path over generated snapshots and generated changes of cabal and check fidelity, the shape of the observation, and removal.
Another property states the leak rule directly: under an inherited name, no added segment and no segment of a set value equals a segment of that name's snapshot value.
A further property draws inherited segments from an alphabet that no other text of the capture file uses and finds none of them in the file's bytes.
Labels require each constructor of a change and each special case of the changed variable, such as an inherited value that becomes empty.
The capture file has a golden file, `infector/fixtures/capture-files/example.json`, written by hand with literal digests.
A round trip, the report's encoding of an item, and the order of its collections complete those tests.
Each refusal of its reader edits the golden file once, and other layouts of the same value fail at their first differing byte.
Those refusals include a top-level value that isn't an object, a missing format, a format that isn't a string, and wrong types inside `set` and `composed`.
They also include an item without a kind, a kind that isn't a string, and the format numbers `1.0` and `1e0`.
An item that isn't an object at the start of its composition fails at its own path, so a reader that skips items can't pass.
A property corrupts the bytes inside a set value and finds no character of that value in the reader's failure.

Further tests of the capture's pure half pin the checked composition, the fingerprints' widths, and the binding of the inherited list.
A property checks that the checked constructor accepts exactly the item lists with an inherited item and no negative index.
Two examples pin a code point past 16 bits and a length past 8 bits in a fingerprint's input.
Two more pin the value failure of an added segment after the whole inherited run and in a value without that run.
Examples pin the run id and the separator of an inherited list, their rendering, and the parser's refusals.
Others pin the observation's failure for a list of another run or another separator.
An example pins the resolution's refusal of a set name of infector, and a composed one may fail either way, since the snapshot lacks such a name too.
The wrapper's decision has an example for each failure with its code and marker name, and one for the success, whose bytes equal the encoding of the expected capture.
Others pin an executable alone, an argument with a space, the first of two salt entries, and each failure's line.
A property draws inherited segments in letters of their own and one defect of the wrapper's input, an inherited list at another separator among them.
It finds no inherited segment in a capture, a failure's line, or a marker.
Examples pin the mode for an absent name, an empty value, and a repeated name whose first entry is empty or nonempty.
Others pin the code alone for six names with a control character, and the line `unexpected-failure`.

The contract suite `infector-contract-test` checks the `infector` executable as cabal's test wrapper from outside the process.
It names the executable in `build-tool-depends` and starts it from its own search path.
The `test` task runs it with the other fast suites, and so does `mise run check`.
Every process starts through one helper that takes the complete environment.
That environment is synthetic, built from a synthetic snapshot through cabal's environment and cabal's changes.
The suite sets its file-system and foreign encodings to UTF-8 with round trips.
The process library encodes the environment with the first and the arguments with the second.
Its tests pin the wrapper mode for a nonempty `INFECTOR_CAPTURE_DIR` before any argument counts as an option, and the command-line tool for an empty one.
They pin the success with its exact capture, empty output streams, one file, an empty working directory, and a suite that never runs.
Each failure code that the environment and the arguments reach, apart from `unwritable-capture-directory`, has its whole shape checked.
That shape is status 5, the marker alone with its line, the line on standard error, and nothing on standard output.
A group searches for a secret value and an inherited segment of the snapshot.
It reads the names and the contents of every file under the test's temporary root, and both output streams.
It covers the success path and each failure path that the wrapper's environment and arguments reach.
Further tests pin UTF-8 without a locale and the working directory's physical spelling under a symbolic link that `PWD` names.
A capture directory that doesn't exist and a capture directory path that names a regular file both give `unwritable-capture-directory`.
A failing decision whose marker the directory refuses gives the same line alone.
A relative capture directory resolves from the wrapper's working directory.
Two tests pin a `+RTS -N -RTS` section among the suite's arguments and a `GHCRTS` that cabal added as the suite's own.
A fresh build without `-rtsopts=ignoreAll` failed both with status 1.
In an incremental build on macOS without the flag, the executable kept its old behavior.
A stand-in shell removes its directory before it replaces itself with the wrapper, which must then end with `unexpected-failure` and status 5.
A variable whose name holds a line feed must give the code alone.
On macOS, the executable that GHC built got `__CF_USER_TEXT_ENCODING` with a value of its own, also over a synthetic value.
The success test thus leaves that variable out of its comparison.
The design expects a real campaign's parent to hold the same value, and no check has confirmed that yet.
In a check on macOS, a throwaway executable that set no encoding passed every encoding test, and the test of an added value passed also under a Latin-1 locale.
The encoding tests thus bite only where the locale decides the encoding.
In the second container run of commit `14f55dc` on `linux/amd64`, they ran and passed under `LANG=C.UTF-8`, a locale under which an executable without its own setting would pass them as well.
The test of a working directory that isn't valid Unicode runs only where the file system accepts such a name.
macOS skips it, and in the same container run the file system accepted the name, the wrapper ran inside the directory, and the test passed.
Run `mise run check` locally to exercise the wrapper on the host file system.
No test can see a write outside the temporary root.

The tests of the first campaign's decisions live in `infector-test`, and every environment in them is synthetic.
Examples pin each option form and each usage error of the command line, and a property reads the options in any order.
A test pins the exit status of every campaign failure through a match that names each constructor, and another pins each rendering literally.
Examples pin the project's `.cabal` file and its test suites, and the build's outcome with a marker beside each ending of cabal.
The matching of suites and captures has an example for each rule and a property over shuffled captures and one defect.
That property also finds no value of the snapshot in any failure.
Each reason that a manifest isn't current has an example beside a current manifest and an example alone.
A property merges repeated current manifests beside manifests that aren't current.
The baseline's reach has examples and a property over generated traces, and a run's environment has a property that keeps no other name of infector.
Examples pin the report and every path of the workspace, and a property keeps the current run and every other name out of the earlier runs.

Further tests in `infector-test` pin the mutant phase, the pipeline's decisions, and inert text.
The mutant phase has five examples.
They cover no mutant, one mutant with one suite, a `killed` verdict in the first of three suites, a mutant without a reaching suite, and the order of runs.
A property drives the phase over generated reaches and observations and compares its runs and statuses with a model and with `classifyMutant`.
It requires a mutant that leaves before its last suite, a mutant without a reaching suite, and a mutant that survives in more than one suite.
Examples pin the observation of a mutant's run with another name in its trace directory, the entries of the capture directory, the cabal request, and the current hashes.
Others pin the report's input with a mutant without a status, the baseline's output files, and the lines and status at the end of a run.
The inert text has an example for each escaped category and a property that compares every escape with a model of the format over generated text.
A property renders every campaign failure that embeds text with generated text in each such place.
That rendering must hold no steering character but a line feed and must equal the rendering of text that the function already escaped.
A property of the same form covers every usage error with an argument, and an example writes an argument with a line feed as one line.
Examples pin the rules for a package description named with a leading dot and for two suites with one `bin-file`.
Others pin a capture spelled with `/./`, two captures and two suites that spell one file differently, the order of the decoded captures, and a relative executable.
A property generates both spellings of each capture.
The rules for a plan without a local test suite and for a unit id that isn't valid Unicode have examples as well.
The exit status and the rendering of each new failure join the two tables of campaign failures.

Six further tests passed on arrival, and a temporary break of the code under test made each of them fail.
They pin an unknown option followed by a separate value, a bare `--`, and both files of a campaign without current manifests.
They also pin a failed baseline over an earlier suite's unknown traced name and paths that aren't valid Unicode kept as given.
The sixth takes a noncharacter as the wrapper's unassigned example.

Further tests in `infector-test` pin the campaign program and the decisions behind it.
The mutant phase takes a map, and its tests run the mutants in ascending order of their ids.
Those tests pass, and a phase that walks the map in descending order fails them.
Examples pin six more campaign failures, the ending of a raw exit code, and a marker's line from its bytes.
A table pins the fixed line of each request whose failure ends the run.
A property lets no embedded text forge a line of a campaign failure, and an example indents the continuation lines of multi-line detail.
An example and a property pin the candidate paths of the component sources.
Scenarios in the model world cover a campaign of the four statuses with its exact report and cabal arguments.
Others cover the statuses 0 and 2 and the replay of cabal's changes.
They also cover a second campaign, two suites, each usage error, and the project's shape.
Others cover the failures of cabal, the captures, the manifests, the runs, and the report.
Further scenarios cover a linked package description, an existing run directory, unreadable files and manifests, and a linked manifest.
Others cover suites that don't start, failed writes of the workspace, and a relative report path.
The last ones reach a plan that doesn't decode, a session that the protocol refuses, and an environment without variables.
Five properties over generated worlds state containment, cabal's environment, the absence of inherited values in writes, the order of the suite runs, and determinism.
Determinism of one world can't fail, since the program and the world are pure, so its property also requires the same log for the environment in another order.
The closed program adds tests for a signal that ended cabal and for the values that the reach and the mutant phase carry.
Others cover paths and random bytes that the protocol can't use, and reads decided before any write.
Further tests of the world refuse a reused or disagreeing trace directory, a run unlike its capture, and a list of a missing directory.
The properties now search every persisted channel for inherited values, take containment's exception from generated report targets, and see earlier runs.
With the program in place, all 556 tests of the suite pass.
Before it landed, 51 of them failed, and each was a test that this paragraph names.
Six tests of the world itself passed already, and so did two pins.
The pins hold a repeated unit id that isn't valid Unicode and a failed run that leaves only a foreign name.

The interpreter's cycle adds tests in both suites.
In `infector-test`, examples keep the spaces of a detail line, and scenarios pin relative canonical paths and an answer of 17 random bytes before any change.
Examples pin `packageShape` beside `componentSources`, the end of a run, the report targets of one path, and the fixed line of every request.
Scenarios pin earlier runs of any kind, failures before a suite's process, and every report target after a failed write.
Others pin an unreadable failure marker and a linked source that the interpreter can't read.
The generated worlds hold earlier runs that are files and links.
In `infector-contract-test`, the interpreter's contract covers every file-system request, the suite runs, and whole programs.
With the interpreter in place, all 572 tests of `infector-test` and all 63 tests of `infector-contract-test` pass.
Before it landed, 12 and 19 of them failed.

The wiring's cycle adds tests as well.
In `infector-test`, a scenario pins a library whose source directories are `.`, `./src`, and `../shared`, and a test of the world pins a walk of a named link.
In `infector-contract-test`, cases pin the interrupted wait of a suite, a child's descriptors, and paths that lead nowhere.
Others pin a write over a link, the canonical path of a directory, missing permissions, and the whole runs.
With the wiring in place, all 573 tests of `infector-test` and all 79 tests of `infector-contract-test` pass.
Before it landed, 15 of the 79 failed.
The exact reports of the whole runs passed on macOS, so the parent and the wrapper held the same `__CF_USER_TEXT_ENCODING` there.

The switch tests of the compile suite check how the plugin switches the arithmetic operator.
Their fixture programs live under `infector/plugin/fixtures/switch`, and each prints one line per site, so a test compares whole outputs.
Baseline tests build each program without the plugin and check its printed lines and the text at each span that a test names.
The traversal tests expect one mutant per traversal form in exact manifest bytes, with its declaration path, and an activation that changes that form's line alone.
An alternative of a `\case` counts among those forms.
Two further sites of the forms program live in modules of their own, so the spans of the other sites stay.
One sits in a local function that `MonoLocalBinds` leaves without generalisation, and the other is the operator of a right section of `-` under `LexicalNegation`.
Each has its manifest entry and its activation at `-O0` and `-O1`.
The activation tests run every site at `-O0` and `-O1`.
The sites include a function that another module inlines at `-O1`, a function with a `Num` constraint used at `Int` and at `Double`, both variants, and two sites in one function.
An unknown id and an empty `INFECTOR_ACTIVE` change nothing.
The rejection tests expect the exact entries of `span-text-mismatch`, `replacement-reads-differently`, and `other-file` beside an accepted site of the same module, and a rejected site never switches.
Two of those entries come from `LINE` pragmas that name the module's own file by another spelling, one beyond the file's end and one on other text.
Unary negation, a module's own operator named `+`, and a module outside the mutable set yield no candidate.
The fixture's written `Show` method prints `42` in the original build and `40` when its addition changes to subtraction.
The pattern synonym builder has no entry in the manifest.
The passed-over program holds a plus sign in an unboxed sum, one in an implicit parameter binding, and two in an `mdo` block.
It also holds one in the record of a field selection and one in the expression of a view pattern.
None of them has an entry in the manifest.
Its two plus signs in a `rec` statement of a `do` block are mutants, and each changes its line.
The constructor and tuple bindings have entries for the operators in their guards, results, and local functions.
The addition in `[1, 40 + 2]` produces `[1, 38]` in both the active mutant and the patched build.
The patch comparison also covers a plus sign in a pattern guard and in a `let` guard.
A helper plugin removes or changes a copy of a fixture's source file after GHC hashed it, and the module then compiles unchanged with an `internal-error` manifest.
A copy with a comment that isn't UTF-8 gives the same result without the helper.
A module in which a `LINE` pragma puts a plus sign at line 0 after the plugin switched another one gives it as well.
That test expects the plugin to drop every switch of the module.
The collision program puts two plus signs on one reported position with line pragmas, in either order, and moves a third onto a plus sign that isn't a candidate.
Its manifests list each moved sign as `displaced`, and each sign that a moved one collides with stays a mutant.
The preprocessed program holds a module under the C preprocessor that expands a macro before a plus sign and one in which nothing expands.
A written plus sign can stay mutable when a macro supplies an operand on the same line.
An expansion that changes the character next to the token records `preprocessed`, and a macro that intercepts the replacement records `preprocessed replacement`.
The run with the id that a displaced or preprocessed candidate would have prints the baseline, and the program's accepted site changes its line in the same session.
The splices program holds written conditions beside an expression splice, a declaration splice, a typed splice, and a quasi-quote that generate conditions and plus signs.
Its manifest lists each splice as a skipped region and no candidate from splice output, and each written condition changes its line alone.
The module ends with an `ANN` pragma, which adds no region.
The annotations program holds an `ANN` pragma of the module and one of a binding beside a written condition, and its manifest lists the condition's mutant and no skipped region.
The notations program holds plus signs below a negation and below a cost-center pragma, and each has a mutant at `-O0` and `-O1`.
Its manifest lists the unexpanded `do` block, the arrow notation, the quote, and the static form as skipped regions without a candidate.
Two tests of the validation pin `validation-exception` with the name of the failed step.
One gives a preprocessed module a preprocessor that removes itself after its first run, and the other gives the desugarer `fromIntegral` in place of `+` under `-Widentities`.
A third keeps `span-text-mismatch` for a replacement that a function-like macro intercepts, where the preprocessor exits with a failure.
A helper plugin gives `lookupEnv` another result type before the plugin builds the probe, and the module then compiles unchanged with an `internal-error` manifest.
A second helper gives `unsafePerformIO` the result type `String`, so the Core of the probe passes Lint with another type than its binder.
The module compiles unchanged then too, and the detail of its `internal-error` manifest gives both types.
The positions program holds plus signs after tabs, in a file with a byte order mark, and after characters beyond ASCII on their own lines and on earlier lines.
Each of them stays a mutant.
The scope program gives the replacement's spelling another meaning in each of six modules, and their candidates get `replacement-not-in-scope` with the expected details.
One of the six hides the plus sign, the replacement of a minus sign.
Its three controls keep their mutants through an explicit import list, a re-export, and another module's operator imported qualified alone.
The shadowing program binds the replacement's spelling in sixteen declarations, each with a binding of its own form, and each candidate gets `replacement-shadowed`.
One of them holds the plus sign in a `where` binding that binds nothing, while its top-level declaration binds the minus sign.
Another binds the plus sign beside a minus sign.
At eleven of them the binding covers the candidate, and a copy patched there printed another line than the mutant.
Two controls keep their mutants: a declaration that binds another operator and one that binds nothing.
Two further modules of the scope program pin the order of the checks: a right section whose module hides the replacement, and an argument that binds the hidden replacement.
The negation program holds the two forms that the negation rule rejects and the accepted `a+b` under `LexicalNegation`.
Its controls are tight forms without the extensions, spaced forms under them, and signs before a tab and at the end of a line.
Its tight right section gets `section`, and its sign in a module that hides `-` gets `negation`, which pins the reading's place in the order.
The validation program holds plus signs at `Int`, at `Double`, and at a polymorphic type with a dictionary, and a minus sign at `Int`.
With the product's catalog all four stay mutants.
With the test catalogs `plus-to-negate` and `plus-to-divide`, the plus signs get `type-mismatch` and `core-lint`, while the minus sign stays a mutant.
The sweeps and the group of replacements take each program's catalog.
For each rejected candidate of those programs, the run with the id that it would have prints the baseline.
An accepted site of the same session changes its line.
The behaviour tests of the rejections, the non-candidates, the uncovered forms, and the absorbed failures run at `-O0` and `-O1`.
Every test that expects nothing to change also expects a change in the same session, so a plugin that switches nothing fails it.

The sweeps compile every switch program with every module mutable, at `-O0` and `-O1`, and compare runs through the oracle.
In the neutrality sweep, the run without variables doesn't differ from the run of the plain build.
The neutrality sweep also runs the sessions that make `Forms.hs`, `Arithmetic.hs`, or `Lazy.hs` mutable alone.
Each case also activates the program's first site that changes a line and expects that line, except for the unrepresentable program, which keeps no mutant.
The fidelity sweep first expects every module's manifest to equal the encoder's output for the expected records.
For each of the 71 accepted mutants, it then builds a copy of the program's sources without the plugin, patched at the expected record's span with its replacement.
The run with the mutant active doesn't differ from the run of that copy, and it differs from the run without variables wherever the site changes a line.
The run of the trace program never reaches two of its mutants, so the sweep can't tell a wrong replacement at those sites.
Cases of the patched copy give it expected records directly, those two among them, so a patch elsewhere or an ignored refusal fails there.
The manifests of one program compiled in two units list the same mutants byte for byte, ids included.

The trace tests compare the whole listing of a trace directory, which holds the name and the bytes of each file.
Their trace program calls one function, takes one branch of another, never calls a third, and calls a fourth a thousand and one times.
Without an active mutant, the run leaves exactly the empty files of the three sites that it evaluates, at `-O0` and `-O1`.
With a mutant active, the run prints that mutant's line and leaves exactly its file, although the run evaluates other guards too.
An active id whose site the run never reaches and an id that no mutant has leave an empty directory and the baseline output.
An empty `INFECTOR_ACTIVE` leaves the same listing as an absent one, and with an empty `INFECTOR_TRACE` the run prints its baseline and succeeds.
A trace directory that doesn't exist fails the run, and standard error names its path.
The program removes the file of its repeated site after the first call, and the file doesn't come back during the remaining calls.
Every test that expects no file also expects a file in the same session, so a plugin that writes nothing fails it.

The laziness program holds a plus sign that ignores its operand `undefined`, and its mutant forces that operand.
Its minus sign divides by zero, while that mutant doesn't, and the program reports both values with a copy of the reporting fixture's module.
The sweeps thus compare an exception with an exception on either side of a switch.
With `FIXTURE_UNCAUGHT` set, the program prints the first value without the report, so the plus sign's mutant fails the run.
With that mutant active and a trace directory, the run fails and still leaves exactly the mutant's file.
At `-O1`, the simplified Core of the activation program's `Main` names the guard of the inlined function's mutant, and at `-O0` it doesn't.
The run of the inlined site at `-O1` thus exercises a switch that `Main` inlined, not a call into the other module.

The tests pin none of the seven limits that the scope section names.
A temporary edit broke the target branch of each test that passed on its first run, and the test then failed.

The compile suite runs GHC in-process through the `ghc` library and registers `Infector.Plugin.plugin` as a static plugin.
Besides `ghc-api`, the compile suite is thus the one component that lists the `ghc` library as a direct dependency.
Its modules live in `test/compile` and `test/common`, except a module whose text differs between GHC series.
Such a module has one copy of each distinct text, in `test/compile-ghc-9.10`, `test/compile-ghc-9.10-to-9.12`, `test/compile-ghc-9.12-to-9.14`, or `test/compile-ghc-9.14`, as the series that compile it.
The tasks `test:plugin-ghc-9.10` and `test:plugin-ghc-9.12` run both suites of the plugin with GHC 9.10.3 and 9.12.4 and the project files `cabal.project.ghc-9.10.3` and `cabal.project.ghc-9.12.4`.
Both projects list the plugin's package and the CLI's package.
They leave out the development package, which requires `base` 4.22.
Each freeze file pins the versions of the dependencies.
Each session gets a fresh output directory and its own unit id, and it compiles fixture modules with `-dcore-lint`, `-dstg-lint`, and `-dcmm-lint` at `-O0` or `-O1`.
A later session through `compileAgain` compiles as `compile` does, over the output directory and the unit id of one earlier session, so a test can observe GHC's recompilation check.
Every fixture compiles at both levels in separate sessions.
The session links a standalone executable, and the test runs that executable with different environment variables.
A test that needs no executable passes `-no-link`, and a test that needs only type checking passes `-fno-code`.
The harness captures every diagnostic as a value, so a test can assert that an ill-typed rewrite fails Core Lint.
A canary plugin in the suite walks the type-checked bindings with a generic traversal and puts `/` of `Fractional` in each `HsVar` node of `+` of `Num`.
Each occurrence thus keeps its wrapper with its type arguments and its `Num` dictionary.
With the canary, the session over the activation program doesn't compile at `-O0` and `-O1`.
One of its messages is an information message without a location that starts with `*** Core Lint errors : in result of Desugar (before optimization) ***`.
Its text shows that `/` expected a `Fractional` dictionary and got a `Num` one.
GHC 9.14 quotes the signature of `/` in that error, and GHC 9.10 and 9.12 name the argument's expected and actual types.
GHC 9.10 and 9.12 thus share one copy of `Harness.CanaryLintError`, and GHC 9.14 has its own.
With the canary, the smoke fixture, which holds no plus sign, compiles, and the product's plugin compiles the activation program in the same test.
In an export without `-dcore-lint`, the activation program compiled with the suite's own canary, and both canary cases failed.
In another export, a canary that threw Lint's header as an error failed both cases too.
The harness parses the fixture flags with `parseDynamicFlagsCmdLine`, because `parseDynamicFlags` also reads package environment files.
GHC 9.14 passes the session's logger to that function, and GHC 9.10 and 9.12 don't.
GHC 9.10 and 9.12 thus share one copy of `Harness.CommandLineFlags`, and GHC 9.14 has its own.
It refuses leftover arguments and flag warnings.
A Template Haskell splice in the suite records the library directory of the compiling GHC.
Before a session starts, the harness refuses to run unless that directory holds `settings` and `package.conf.d/<cProjectUnitId>.conf`.
There `cProjectUnitId` comes from `GHC.Settings.Config` and names the linked `ghc` library.
The differential oracle compares exit codes and the bytes of both streams within a deadline, and a run past its deadline always counts as a difference, never as agreement.
The fixtures report forced values and exceptions on standard output, so the comparison covers values, exceptions, and termination.
The neutrality sweep compares the instrumented binary without variables with the plain binary.
The fidelity sweep compares the binary with a mutant active with the patched source compiled without instrumentation.

Experiment 5 measured such a harness with a prototype plugin and the Lint flags on.
The static plugin behaved like the dynamically loaded prototype for activation, trace files, and inlining across modules at `-O1`.
The linked fixture executable ran with an environment that held only the `INFECTOR_*` variables.
Eight sessions in a row and up to eight concurrent sessions in threads gave identical results.
A Core Lint failure didn't throw: `load` returned `Failed`, and one message without a location started with `*** Core Lint errors : in result of Desugar (before optimization) ***`.
The same ill-typed rewrite without the Lint flags loaded successfully.
With an absolute output directory, `ml_hi_file` was `<outputdir>/<Module>.hi`, and `ml_hs_file` was the target path as given.
A three-module fixture took about 0.27 s to compile and link with the plugin, and the link took about 0.15 s of that time.
A Template Haskell fixture with link took 0.5 to 0.7 s.

A Template Haskell fixture needs its own unit id per session.
In experiment 5, such a fixture failed from the second session in one process with the runtime linker's error `I found a duplicate definition for symbol`.
The cause was that objects of the home unit `main` carry no unit prefix.
A different `-this-unit-id` per session fixed that failure, and so did `-fexternal-interpreter` or `-fbyte-code-and-object-code -fprefer-byte-code`.
Runtime linker errors bypassed the log hook and went to the process's standard error.
If the in-process harness proves unworkable, the fallback compiles fixtures with the real `ghc` and the workspace's plugin package database, as experiment 2 did.

The first plugin tests check that a mutant id depends deterministically on every input and that one path compiled in two units yields one id.
The manifest tests cover a module without candidates.
The switch tests cover a switch in a top-level constant, neutrality, activation, and optimization levels.
They also cover inlining across modules and polymorphic functions with dictionaries.
The compile suite also covers preserved laziness and rejection of out-of-scope or shadowed spellings.
The inlining tests compile at `-O1` or higher, because at `-O0` the interface carries no unfolding.
The coverage tests compare the source positions and labels in each module's mix file and check which boxes the program reached.
They compare inactive switches with an ordinary build of the original source at `-O0` and `-O1`.
For an active switch, the reference build changes `n + 1` to `n - 1` in a guard and takes the other branch.
At `-O0`, the tests also compare every execution count.
Exclusion fixtures cover Template Haskell, `deriving`, record selectors, linear types, and a `-Wall -Werror` file pragma.
They also cover Safe Haskell, `Strict`, `RebindableSyntax`, and `OverloadedStrings`.
Golden manifests complete the plugin suite.
The recompilation tests run the forms program twice over one output at `-O0`, with a helper that records each module whose type checking finishes.
The helper answers `purePlugin`, since a helper with GHC's default answer made every module recompile in an export.
The section on recompilation gives what each later session type-checks and writes.

`mise run bench:compile` generates 5,000 exported `Int -> Int` functions, each adding a distinct constant.
It times ordinary and instrumented `ghc -O1 -c -fforce-recomp` builds of the same source in separate output directories.
Every instrumented build must report one addition-to-subtraction mutation on each expected line.
The benchmark fails if the manifest lists rejected candidates or skipped regions.
After warming both builds, the benchmark alternates which runs first across three measured pairs.
The median ratio of instrumented to ordinary elapsed time must be at most three for this module.
On macOS arm64 with GHC 9.14.1, the median fell from 3.44 to 2.86 when guards shared the IO runner and id decoder.
For primitive `Int` and `Word` arithmetic with a constant, an optimized build can select a signed offset before evaluating the operand.
GHC emits one arithmetic operation for both alternatives, as described in [Select machine offsets after GHC simplifies arithmetic](adr/select-machine-offsets-after-ghc-simplifies-arithmetic.md).
The benchmark compiles a separate caller using the timed interface and checks that growing from 10,000 to 1,000,000 calls adds at most 64 KiB of heap allocation.
With GHC 9.14.1 on macOS arm64, the median ratio was 2.997 before skipping proof checks on standalone literals and selecting signed offsets.
Across three benchmark runs with both optimizations, the median ratios were 2.633, 2.475, and 2.562.
The medians immediately before and after the reachable decision change were 2.599 and 2.577 on the same machine.
The caller allocated 5,056 bytes at each iteration count.
A repeat on the same macOS arm64 machine measured a median of 2.680 with GHC 9.14.1 and 2.475 with GHC 9.14.2.
The three ratios with GHC 9.14.2 were 2.475, 2.447, and 2.508.
The caller allocated 5,080 bytes at both iteration counts with GHC 9.14.2.
Experiment 2 measured such a module at 2.2 times the plain compile time at `-O1` and 4.5 times at `-O0`, with an object file about four times as large.
The design accepts the cost at `-O0` as known and records it.

After the ratio and the allocation passed their limits, the same benchmark measures a second module, which turns on `CPP` and holds 200 functions of the same form.
The plugin replays the preprocessor over that module for each candidate.
The checks of the manifests apply to the second module too, but its ratio has no budget.
The last line of the output gives both median ratios, each with its count of candidates.

Proof search timings compare the extracted checker at `2538a7a` with the reachable decision checker on macOS arm64 using GHC 9.14.1 at `-O1`.
Elapsed times include process startup.
After testing `x == 1` through `x == 14` in a disjunction, changing the final `x < 1` to `x <= 1` took 14.35 s to prove with exhaustive search and 18 ms with reachable decisions.
With a boundary of 15, finding a counterexample took 26.08 s and 18 ms respectively.
The guard timings are means over two runs of the exhaustive checker and eleven runs of the reachable decision checker.
Checking 200 pairs of balanced trees with 16 distinct leaves per tree took 238 ms before the change and 18 ms after it.
The second tree in each pair negates every test and swaps its branches.
For 500 pairs of Boolean expressions that force all eight variables in the same order, mean time fell from 115 ms to 81 ms.
With GHC 9.14.2, the reachable decision checker proved the guard in 16.8 ms and found the counterexample in 16.4 ms on average over eleven runs each.
Checking the 200 tree pairs averaged 16.6 ms over nine runs, and checking the 500 Boolean pairs averaged 68.8 ms over five runs.

Fast pure tests cover the engine logic, including deadline boundaries and completion-order permutations.
Process supervision has contract tests on real processes.
They synchronize readiness through FIFOs, deadlines through injected timers, and process exit through the release of a `flock`, and they never sleep.

The end-to-end fixtures cover tasty, hspec, a project with more than one package, and a source directory that a test suite shares with the library.
They also cover a test that starts its own package's executable, a mutant that never terminates, an unstable baseline, a failing baseline, and a broken build.
A project whose `cabal.project` turns the plugin off in a `package` stanza expects an infrastructure error that names the stanza.
A package with coverage turned on and a suite that clears `INFECTOR_ACTIVE` before the mutation site complete the set.
That last fixture expects `not activated` and exit status 2.
The plain fixture uses only the libraries supplied by its compiler and disables package repositories.
The suites share the store and the plugin cache.
As an acceptance demonstration, infector runs on a small published package without modifying it.

## Unverified assumptions and fallbacks

The static checks covered the cabal 3.16 and GHC 9.14.1 sources and the official documentation of both.
The experiments of 2026-11-30 then tested the assumptions that the reading left open, and the preceding sections state their results.
Each assumption that follows remains unverified and comes with its fallback or the work that checks it.
Every experiment ran on macOS arm64.
A run on Linux also has to check how GHC loads the shared libraries of the plugin's internal libraries.
GHC loaded them by absolute path on macOS in experiment 6.
On 2026-12-02, a container of the image `ubuntu:24.04` on `linux/amd64` ran the four `run` steps of the gate job on an export of commit `14f55dc`.
`mise x -- cabal update` passed there.
Each of `mise run check`, `mise run e2e`, and `mise run advisories` failed within seconds.
None of the three reached a gate or a suite.
cabal-install 3.16.1.0 couldn't move a built package into its store, whose path held `..` through the workflow's `CABAL_DIR`.
A control in the same container built a scratch project with one dependency under a `CABAL_DIR` without `..` and failed the same way under one with `..`.
The workflow now puts cabal's directory below the runner's temporary directory, whose path holds no `..`.
No suite ran in that container.
A second run of the same image on the same export set `CABAL_DIR` to `/home/runner/work/_temp/cabal`, the path that the fixed workflow gives on a hosted runner.
It ran as a user that isn't root, under `LANG=C.UTF-8`, and under the emulation of `linux/amd64` on an Apple Silicon host.
All four steps exited with status 0: the ten gates accepted, every fast and slow suite passed, and the advisory command passed its five steps.
The `cabal` process printed `Ticker: poll failed: Interrupted system call` many times, in passing steps too, and no check tied that line to the emulation.
The gates, the suites, and the advisory command thus pass on `linux/amd64` in a container, under emulation and a UTF-8 locale.
The container experiment covered an exported checkout under a UTF-8 locale.
The full suites and Cabal cache steps later passed in the [first public Ubuntu workflow](https://github.com/34dipity/infector/actions/runs/47745673262).
The suites that load the plugin passed there, but no check looked at how GHC loaded the shared libraries of the plugin's internal libraries.

The sweeps of the compile suite run a switch of every operator in `productCatalog`, the condition switch among them.
The forms that `productCatalog` leaves out remain unbuilt: `const id` at the head of a statement deletion or an operand selection, the rule for `NegApp`, and literal leaves.
Experiment 1 measured the shapes that they rewrite, but no experiment ran them.
The work that builds such a form checks it with Core Lint at `-O0` and `-O1`, the neutrality and fidelity tests, and the coverage comparison.
An operator whose form fails those tests produces no candidate until a form passes.

Experiment 5 compiled a splice and showed that its output reaches the plugin with the splice's own span, so the exclusion is necessary.
No experiment compiled quotes or quasi-quotes, and no experiment ran the exclusion itself.
The fixture `fixtures/switch/splices` of the plugin tests runs the exclusion over an expression splice, a declaration splice, a typed splice, and a quasi-quote.
The fixture `fixtures/switch/notations` holds a quote, a static form, arrow notation, and a `do` block under `ApplicativeDo`.
No end-to-end fixture holds Template Haskell.

No experiment compiled a module with `RebindableSyntax` or code from a `deriving` clause.
Under `RebindableSyntax`, literals, `if` expressions, and `do` blocks can resolve to the user's own functions, so their shapes may differ from the measured ones.
An operator that resolves to a user's function doesn't match a catalog name.
The design expects derived code to arrive as compiler-generated code or to fail the span-text check.
The exclusion fixtures for `deriving` and `RebindableSyntax` check both expectations, and a shape that differs never becomes a candidate.

No experiment ran the fingerprint splice under the Haskell Language Server or with GHC's `-working-dir` flag.
In both cases GHC's working directory may differ from the package directory, so the splice's relative paths may not resolve.
A campaign uses only plugins that cabal built, where experiment 7 measured the working directory, so the open case concerns only work on the plugin's own sources.

No experiment checked the interface path under cabal's default build directory `dist-newstyle`.
The manifest lands beside the interface file, and the CLI finds the output directory through the build plan.

A change to the session file's content alone would never reach GHC while the flags stay identical.
That statement comes from cabal's measured behavior, and no experiment tested it directly.
The content-addressed session file makes the question moot, because every change to the content also changes the flags.

If `waitid` with `WNOWAIT` doesn't behave as expected on macOS, the contract tests of the execution engine work decide the replacement.

The product's future dependencies must support GHC 9.10.1, 9.12.1, and 9.14.1, and the work that introduces each dependency checks that support with `cabal build --dry-run`.
A dependency without support gives way to an alternative with the same role.

The plugin inside GHC still reads paths in GHC's locale, so a project path beyond ASCII under a locale that isn't UTF-8 stays unverified.
