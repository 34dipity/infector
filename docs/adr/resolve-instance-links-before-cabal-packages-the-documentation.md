---
status: accepted
date: 2026-12-06
---

# Resolve instance links before Cabal packages the documentation

## Context

Haddock 2.33 links instance methods to missing anchors.
It also links to private modules absent from the API reference.
Cabal strips executable permissions when it archives sources for installation.

## Decision

Pass the renderer's absolute path to Cabal from the checkout and source archives.
Repair pages before archiving.
Answer Cabal's version query with the installed Haddock before building the renderer.
Use the class declaration for a method and the shipped source for a private module.
Read the private protocol interface to document the plugin's reexports.
Use the compiler's installation path for local dependency links.

## Alternatives

A custom setup script can process documentation.
The cabal-install 3.16 planner disables per-component builds required by the plugin's private libraries.
Editing a finished archive would leave the local API reference with different links.
A relative [Haddock path](https://github.com/haskell/cabal/blob/cabal-install-v3.18.2.0/cabal-install/src/Distribution/Client/ProjectPlanning.hs#L4413-L4430) fails in dependency directories.

## Consequences

Both packages keep Cabal's archive format.
Source distributions include the renderer.

## Confirmation

Build each source distribution's reference and follow its module, index, and source links.
Retire the driver when the supported toolchain produces correct destinations without it.

[Cabal program locations](https://github.com/haskell/cabal/blob/cabal-install-v3.16.1.0/cabal-install/src/Distribution/Client/ProjectConfig/Legacy.hs#L1974-L1993), [component planning](https://github.com/haskell/cabal/blob/cabal-install-v3.16.1.0/cabal-install/src/Distribution/Client/ProjectPlanning.hs), and [source archive permissions](https://github.com/haskell/cabal/blob/cabal-install-v3.16.1.0/cabal-install/src/Distribution/Client/SrcDist.hs#L85-L96)
