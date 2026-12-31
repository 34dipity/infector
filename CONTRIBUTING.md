# Contributing to Infector

## Report a bug

Open a [bug report](https://github.com/34dipity/infector/issues/new?template=bug_report.md) with a small Cabal project or a test that reproduces the problem.
For an unexpected mutation result, include the mutant ID or source location and the status you expected.
For a security concern, follow the [private reporting instructions](SECURITY.md).

## Test a change

On Linux or macOS, activate the pinned tools from the checkout.

```sh
mise trust
mise install
eval "$(mise env -s bash)"
```

To try a change with the CLI, install it from the checkout.
With GHC 9.14.1, 9.12.4, 9.12.1, 9.10.3, or 9.10.1, add the project file of that release to the command, such as `--project-file=cabal.project.ghc-9.12.4`.

```sh
mkdir -p "$HOME/.local/bin"
cabal install infector:exe:infector --installdir="$HOME/.local/bin" --install-method=copy --overwrite-policy=always
export PATH="$HOME/.local/bin:$PATH"
```

GitHub runs `mise run check:ci` on pull requests.
It checks Haskell and Cabal formatting, lints Haskell and workflows, validates the report schema, and builds both source archives.
The task restates six gates as a shell script, and `mise run test:gates` fails when the script and the gates start different runs.
After a change to that script or to one of those gates, change the other side to match.
For changes to package descriptions, project files, or the policy package, run `mise run check:packages` and `mise run advisories` locally before pushing.
GitHub runs both checks on pull requests and merge groups that change their inputs.
It then runs `mise run test:gates`, the fast suite of the gates themselves.
GitHub also scans the pinned dependencies on `main` daily so newly published advisories surface between changes.
To run the daily scan on demand, select `advisories_only` in the `check` workflow.
Start Docker and run `mise run check` from the checkout.
The command checks the Haskell packages, verifies the Rocq proofs, and compares the extracted checker with the version that Infector ships.

Run `mise run e2e` when a change affects builds, suite execution, or report output.
For a packaging change, run `mise run test:distribution` to check both source archives outside the checkout.
Run `mise run check:local` for the full local verification before merging a release proposal.
The last task is `mise run test:core-mutations`.
The [first full campaign](https://github.com/34dipity/infector/issues/80#issuecomment-8222839814) took 2 hours and 23 minutes.
It uses the unit suite to measure mutations in the `infector` package and writes `dist-infector/core.json`.
The task fails if the [mutation score](docs/README.md#choose-a-score-threshold) falls below 73%.
GitHub runs `mise run check`, `mise run e2e`, and `mise run test:compilers` on Linux every week, and no pull request waits for that run.
To run them on a branch, such as the release proposal's, run `gh workflow run full-verification.yml --ref release-please--branches--main`.
A branch takes that run once it holds the workflow file, which the update in [Prepare a GitHub release](#prepare-a-github-release) brings from `main`.
In a pull request, link the issue and include the command and result that verify the change.

## Check package dependencies

Run `mise x -- cabal update` and `mise run deps:outdated` to compare every package in `cabal.project` and the root freeze file with Hackage.
Cabal lists newer major versions and updates to frozen packages.
The check fails when a direct dependency excludes a newer release in its current major series.
When updating the compiler or cabal-install, verify the release with the bundled plugin and regenerate the freeze file with the selected compiler.
Keep the previous release reproducible with its own Cabal project file and freeze file.
Run `mise run test:compatibility` to build and exercise the plugin with GHC 9.14.1, cabal-install 3.16.1.0, and `cabal.project.ghc-9.14.1.freeze`.
Run `mise run test:plugin-ghc-9.12` to run the plugin's suites with GHC 9.12.4, cabal-install 3.18.2.0, and `cabal.project.ghc-9.12.4.freeze`.
Run `mise run test:compatibility-ghc-9.12` to build the CLI with GHC 9.12.4 and run its unit and contract suites.
The task then runs campaigns through that build and through a build with GHC 9.12.1, cabal-install 3.16.1.0, and `cabal.project.ghc-9.12.1.freeze`.
Run `mise run test:distribution-ghc-9.12` to install the CLI from its source archive with GHC 9.12.4 and run a campaign with it.
Run `mise run test:plugin-ghc-9.10` to run the plugin's suites with GHC 9.10.3, cabal-install 3.18.2.0, and `cabal.project.ghc-9.10.3.freeze`.
Run `mise run test:compatibility-ghc-9.10` to build the CLI with GHC 9.10.3 and run its unit and contract suites.
The task then runs campaigns through that build and through a build with GHC 9.10.1, cabal-install 3.16.1.0, and `cabal.project.ghc-9.10.1.freeze`.
Run `mise run test:distribution-ghc-9.10` to install the CLI from its source archive with GHC 9.10.3 and run a campaign with it.
`mise run test:ghc-9.12` and `mise run test:ghc-9.10` each run the three tasks of their series.
`mise run test:compilers` runs `mise run test:compatibility` and then those two tasks.
The table `vars` of `mise.toml` names each of those compilers with its cabal-install once, and the tasks read the pair from there.

## Keep the user guide equal to the code

The [user guide](docs/README.md) holds three fenced blocks that the fast suites render from the code.
A case of `infector:test:infector-test` compares the block of the usage text under `Look up an option`.
A case of `infector-plugin:test:infector-plugin-compile-test` compares the operator IDs and the rows of replacements under `Look up an operator`.
After a change to the usage text or to the operator catalog, paste the expected blocks of the failing case into the guide.
Each case reads `docs/README.md` from its package directory, and both packages ship the guide.

## Verify the source distributions

From the checkout, run `mise run test:distribution` to build both archives and test them outside the source tree.
The check installs the CLI from its own archive and exercises a surviving mutation before and after adding a boundary assertion.

## Build the API reference

From the checkout, generate the documentation archives for Hackage with the following command.

```sh
cabal run docs/haddock-links.hs -- build --project-file=cabal.project.haddock --haddock-for-hackage infector:lib:infector infector-plugin:lib:infector-plugin
```

The renderer supplies its absolute executable path so Cabal can use it in dependency build directories.
Cabal writes both archives to `dist-newstyle`.
Run `mise run test:docs` to check the module pages, source listings, assets, and Quick Jump entries from fresh source distributions.
Run `mise run test:links` to check the links in the Markdown documentation, including external sites.
After publishing each source package, pass its documentation archive to `cabal upload --documentation --publish`.
The user guide gives the [command for an unpacked source distribution](docs/README.md#build-the-api-reference).

## Verify upstream suites

From the Infector checkout, run `mise run test:upstream` to fetch the pinned Parsec and containers commits over HTTPS with Git.
The task runs the public suites before checking each mutation and Infector's regression cases.
The checker uses QuickCheck replay seed `42` for plain builds, instrumented builds, and builds with a source patch.
On failure, the checker prints the path to the temporary workspace and keeps the test output.
Use the commands below to replay a single change in the corresponding repository.
For a failing QuickCheck property, inspect its counterexample in the reported output before starting another campaign.

### Replay the containers tests

At the root of haskell/containers at 953428ad, run all suites on the selected library.

`set-properties` detects the changed rank in `lookupIndex`.

```sh
infector run --mutate-package containers --mutant e5d9e7a1ce0d0fb8
```

`intset-properties` detects the change in `isProperSubsetOf` on two empty sets.

```sh
infector run --mutate-package containers --mutant c00e12371d7dc3e6
```

`seq-properties` detects a lost element when `chunksOf` splits a singleton sequence into chunks of size 2.

```sh
infector run --mutate-package containers --mutant d361c8b7cdfaabf2
```

Changing the unsigned bound in `splitAt` splits `[1,2]` at index 2 into `[1]` and `[2]`.

```sh
infector run --mutate-package containers --mutant acaa852ddd1fcc3f
```

Changing `takeWhile` to `dropWhile` in `Data.Tree.levels` makes `tree-properties` time out.

```sh
infector run --mutate-package containers --mutant e36e5d1645d2d0a1
```

Reading up to four levels gives `[[1],[2,3],[4]]` in the original and `[[],[],[],[]]` in the mutant.

```sh
ghc -ignore-dot-ghci -e 'import Data.Tree' -e 'take 4 (levels (Node (1 :: Int) [Node 2 [], Node 3 [Node 4 []]]))'
```

Changing the second term of the bit queue's display range removes its high word.

```sh
infector run --mutate-package containers --mutant 1d4ccec3b765d736
```

The public `prop_bcc` property detects a change from `min` to `max` in `Data.Graph.bcc`.
The triangle test supplies the edges `[(1,2),(2,1),(2,3),(3,2),(3,1),(1,3)]`.
Its sorted components change from `[[1,2,3]]` to `[[1,3],[2,3]]`.

```sh
TASTY_QUICKCHECK_REPLAY=42 infector run --mutate-package containers --mutant 702af28e0fcdce24
```

No public suite reaches the addition in `Data.Graph.indegree`.

```sh
infector run --mutate-package containers --mutant 26ee2fcdf952ff6d
```

Infector checks incoming edge counts `[0,2,1,0]` for edges `[(0,1),(0,1),(1,2)]` on vertices 0 through 3.

`graph-properties` still finds the right vertex after changing the binary search midpoint.

```sh
infector run --mutate-package containers --mutant 42e88709453bf3ac
```

Looking up the last of 1,023 keys takes 10 comparisons with `div` and 512 with `mod`.

### Parsec

At the root of haskell/parsec at 6845fdd1, replay each change alone.

No public suite reaches the character literal boundary.

```sh
infector run --mutant 0af8b3a0b1adbef2
```

Quoted U+001A survives the public suites.

```sh
infector run --mutant 9a3c62599530446c
```

`Bug35` detects the subtraction in the numeric parser.

```sh
infector run --mutant 98f8c20725cac426
```

No public suite reaches the equality method for `ParseError`.

```sh
infector run --mutant 1c1c3c6d89fc01e7
```

The mutant compares the error positions with `/=`.

```sh
infector run --mutant 9c4242eb3f987805
```

The mutant compares the error messages with `/=`.

```sh
infector run --mutant 8cb7ef2505a2c3aa
```

Infector's equality test detects all three changes using errors with matching and differing positions and messages.

No public suite reaches the tab stop calculation.

```sh
infector run --mutant 5aae69bc199c75b6
```

After one letter and a tab, `sourceColumn` returns 9 with `mod` and 10 with `div`.

The mutant makes `javaStyle` match reserved words case-sensitively.

```sh
infector run --mutant 08849344d88d0305
```

The mutant makes `emptyDef` match reserved words case-insensitively.

```sh
infector run --mutant f5101a1b8246d83e
```

The public suites reach neither setting.
Infector checks how each parser handles `"class"`, `"CLASS"`, and `"className"`.

## Prepare a GitHub release

Release Please opens or updates one pull request for the CLI and the bundled plugin when release-worthy Conventional Commits reach `main`.
It leaves the branch on an older `main` when later commits don't change the proposal.
Update the branch first, and check out its new head in a full clone without changes to tracked files, which holds the tree that the merge tags.
GitHub can apply the update after the command returns, so the ancestry check stops the steps until the fetched head contains `main`.
Repeat the fetch and the steps after it until the check passes.

```sh
branch=release-please--branches--main
test -z "$(git status --porcelain --untracked-files=no)" &&
  gh pr update-branch "$branch" &&
  git fetch origin +main:refs/remotes/origin/main "+${branch}:refs/remotes/origin/${branch}" &&
  git merge-base --is-ancestor origin/main "origin/${branch}" &&
  git switch --detach "origin/${branch}"
```

Review the proposed version and changelog, then verify the candidate using the [project's verification strategy](docs/architecture.md#verification-strategy).
Before merging, run `gh workflow run attest-source-archives.yml --ref release-please--branches--main` for a dry run of the Attest source archives workflow.
A dry run builds and validates the assets from any branch without attesting or attaching them.
If `main` changes before the merge, update the branch again and repeat the verification and the dry run.
Merge the release pull request when ready to reserve the version tag and create a draft GitHub release.
The tag fixes the workflow that later runs for it, so merge changes to the workflow before the release pull request.
Run `mise run test:distribution` at the tagged revision to test installation and use of both source packages.

At the tagged revision, build both archives and their CycloneDX bills of materials locally.
Then run the workflow on the tag without `dry_run`.
It builds the same assets, attests their provenance and each bill, and attaches them with a `SHA256SUMS` file to the draft.
The attaching job refuses a draft that holds a different asset of the same name before it attaches anything.
If the run stops while attaching, re-run its failed jobs, which reuse the run's assets for 7 days.
After that, delete the run's assets from the draft before running the workflow again.

```sh
version=$(cat version.txt)
assets=$(mktemp -d)
mise run release:assets "$assets"
gh workflow run attest-source-archives.yml --ref "v$version" -f dry_run=false
```

After the run succeeds, check that the attestations cover the local archives, and publish the draft once.
Each bill records the time of its run, so only the archives match byte for byte.

```sh
for archive in "$assets"/*.tar.gz; do
  gh attestation verify "$archive" --repo 34dipity/infector \
    --signer-workflow 34dipity/infector/.github/workflows/attest-source-archives.yml --source-ref "refs/tags/v$version"
done
```

Use a new version tag when a published asset needs a correction.

To check the release automation's credentials, run the Release proposal workflow on `main` with `verify_only` selected.
The check requests read access and verifies that the GitHub App token covers only the Infector repository.
Credential checks use a separate queue from release updates.

## Publish the source packages

Upload the attested archives attached to the published GitHub release, so Hackage receives the same bytes.
Verify both downloaded archives as described in [Verify the release assets](#verify-the-release-assets) before uploading them.
Hackage accepts each version once, so upload both archives as package candidates first.

```sh
version=$(cat version.txt)
gh release download "v$version" --pattern '*.tar.gz'
mise x -- cabal upload "infector-plugin-$version.tar.gz" "infector-$version.tar.gz"
```

Check each candidate page for warnings, the description, the changelog, and the source repository links.
To preview a candidate's API reference, pass its documentation archive to `cabal upload --documentation` without `--publish`.
Publish the plugin first, because the CLI's end-to-end suite depends on it.
The second command runs after the plugin's upload succeeds.

```sh
mise x -- cabal upload --publish "infector-plugin-$version.tar.gz" &&
  mise x -- cabal upload --publish "infector-$version.tar.gz"
```

When resuming an interrupted release, open `https://hackage.haskell.org/package/infector-plugin-$version` and publish the CLI after the page exists.

Then upload both documentation archives as described in [Build the API reference](#build-the-api-reference).
Authenticate with a Hackage API token through `--token` or the `token` field of the Cabal configuration.

## Verify the release assets

Each release attaches both archives, a CycloneDX bill of materials for each, their `SHA256SUMS` file, and the Sigstore bundles of the attestations.
Set `version` to the release's version, for example with `version=$(cat version.txt)` in a checkout of its tag.
The commands read the archives, the bills, and the bundles from the current directory, and the first line fetches the missing ones.

The first loop checks that each archive and each bill came from the attestation workflow at the release tag.
The second checks that the same workflow attested a bill of materials for each archive.
Each command reads its attestation from an attached bundle and prints the identifier of the repository that the certificate records.
Compare each printed identifier with `1485869090`, the identifier of this repository, which a rename keeps.

With `--bundle`, `gh attestation verify` compares `--repo` with the repository's name at signing.
It can't detect a rename or another repository under that name, so the identifier carries the proof.
Set `repository` to the name at signing, which is `P4suta/infector` for `v0.1.0` and `34dipity/infector` for each later release.

```sh
gh release download "v$version" --repo 34dipity/infector --skip-existing
repository=34dipity/infector
workflow="$repository/.github/workflows/attest-source-archives.yml"
identifier='.[].verificationResult.signature.certificate.sourceRepositoryIdentifier'
for asset in "infector-$version.tar.gz" "infector-plugin-$version.tar.gz" "infector-$version.cdx.json" "infector-plugin-$version.cdx.json"; do
  gh attestation verify "$asset" --bundle "infector-$version.provenance.sigstore.json" --repo "$repository" \
    --signer-workflow "$workflow" --source-ref "refs/tags/v$version" --format json --jq "$identifier"
done
for archive in "infector-$version.tar.gz" "infector-plugin-$version.tar.gz"; do
  gh attestation verify "$archive" --bundle "$archive.bill.sigstore.json" --repo "$repository" \
    --predicate-type https://cyclonedx.org/bom \
    --signer-workflow "$workflow" --source-ref "refs/tags/v$version" --format json --jq "$identifier"
done
```
