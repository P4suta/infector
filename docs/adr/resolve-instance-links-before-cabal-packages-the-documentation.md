---
status: proposed
date: 2026-12-06
---

# Resolve instance links before Cabal packages the documentation

## Context

Haddock 2.33 links instance methods to missing anchors.
It also links to private modules absent from the API reference.
Cabal strips executable permissions when it archives sources for installation.

## Decision

Select the driver in a documentation project and repair Haddock's pages before archiving.
Answer Cabal's version query with the installed Haddock before building the renderer.
Use the class declaration for a method and the shipped source for a private module.
Read the private protocol interface to document the plugin's reexports.
Use the compiler's installation path for local dependency links.

## Alternatives

A custom setup script can process documentation.
The cabal-install 3.16 planner disables per-component builds required by the plugin's private libraries.
Editing a finished archive would leave the local API reference with different links.

## Consequences

Both packages keep Cabal's standard build and archive format.
Generating the corrected reference requires the driver in the source distribution.

## Confirmation

Build each source distribution's reference and follow its module, index, and source links.
Retire the driver when the supported toolchain produces correct destinations without it.

[Cabal program locations](https://github.com/haskell/cabal/blob/cabal-install-v3.16.1.0/cabal-install/src/Distribution/Client/ProjectConfig/Legacy.hs#L1974-L1993), [component planning](https://github.com/haskell/cabal/blob/cabal-install-v3.16.1.0/cabal-install/src/Distribution/Client/ProjectPlanning.hs), and [source archive permissions](https://github.com/haskell/cabal/blob/cabal-install-v3.16.1.0/cabal-install/src/Distribution/Client/SrcDist.hs#L85-L96)
