---
status: accepted
date: 2026-12-05
---

# Enable maintainer executables on request

## Context

With cabal-install 3.16.1.0, installing `infector:exe:infector` also selected the two private executables.
Cabal built them in `libexec` and tried to copy them from `bin`, so the documented installation failed.
[Cabal defines the installation directory of private executables](https://cabal.readthedocs.io/en/3.16/cabal-package-description-file.html#pkg-field-executable-scope).

## Decision

Keep `infector` as the default executable.
Enable the private executables through the manual Cabal flag `maintainer-tools` in the tasks that run them.

## Alternatives

A separate package would keep the executables outside both release archives.
When Cabal failed to install the CLI, both tools depended on its private protocol library.
A separate package would then have required another library boundary or a copy of the protocol code.

## Consequences

A normal installation builds the CLI.
Both tools now use the [private library `internal`](expose-one-module-as-the-campaign-library.md) for their protocol types.

## Confirmation

A Cabal package with the manual flag off installed its public command and left the private executable out of the installation directory.
The distribution check installs Infector from its checkout and its source archive into empty directories.
Reconsider the flag when the supported cabal-install can install one executable from a package with buildable private executables.
