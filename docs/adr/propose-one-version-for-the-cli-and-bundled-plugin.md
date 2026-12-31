---
status: accepted
date: 2026-12-07
---

# Propose one version for the CLI and bundled plugin

## Context

The CLI source archive includes the GHC plugin sources and its Cabal package description.
Both public packages start at 0.1.0, and the repository has no published version tag.

## Decision

Use one Release Please pull request for both packages.
Start the first changelog at the revision preceding the guarded equivalence changes prepared for the public repository.
Merging a release proposal reserves the version tag and creates a draft GitHub release.
Publish the draft after attaching the verified source archives.

## Alternatives

Independent versions would let a plugin release precede a CLI release.
The CLI would still ship its own copy of the plugin and need to identify its matching package.

## Consequences

Both archives carry the proposed version even when a change affects only one package.
The release tag identifies the source used to build both archives.

## Confirmation

Compare the release version with both archive names and build a consumer of both libraries.
Reconsider independent versions if the CLI stops shipping the plugin sources.

[Release Please manifest configuration](https://github.com/googleapis/release-please/blob/v17.6.0/docs/manifest-releaser.md)
