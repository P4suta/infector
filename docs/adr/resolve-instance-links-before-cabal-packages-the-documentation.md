---
status: proposed
date: 2026-12-06
---

# Resolve instance links before Cabal packages the documentation

## Context

Haddock 2.33 writes instance method links to missing anchors on the page for the instance type.
It also links to private modules whose API pages Cabal omits.

## Decision

Select the driver through Cabal and repair Haddock's generated pages before archiving.
Answer Cabal's version query with the installed Haddock before building the renderer.
Use the class declaration for a method and the shipped source for a private module.
Read the private protocol interface to document the plugin's reexports.
Use the compiler's installation path for local dependency links.

## Alternatives

A custom setup script can process documentation, but cabal-install 3.16 disables per-component builds for custom setup scripts.
The plugin needs per-component builds for its private libraries.
Editing a finished archive would leave the local API reference with different links.

## Consequences

Both packages keep Cabal's standard build and archive format.
Generating the corrected reference requires the driver in the source distribution.

## Confirmation

Generate documentation from each source distribution and follow links in the module pages, index, and source listings.
Retire the driver when the supported toolchain produces correct destinations without it.

[Cabal program locations](https://github.com/haskell/cabal/blob/cabal-install-v3.16.1.0/cabal-install/src/Distribution/Client/ProjectConfig/Legacy.hs#L1974-L1993) and [Cabal component planning](https://github.com/haskell/cabal/blob/cabal-install-v3.16.1.0/cabal-install/src/Distribution/Client/ProjectPlanning.hs)
