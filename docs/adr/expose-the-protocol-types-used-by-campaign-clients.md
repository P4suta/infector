---
status: proposed
date: 2026-12-05
---

# Expose the protocol types used by campaign clients

## Context

A separate Cabal app ran a campaign and then failed to import the parser for a mutation ID.
Reexporting the protocol modules fixed the import, but the Hackage documentation archive omitted their pages.

## Decision

Compile the shared protocol sources in the main `infector` library and expose the modules used in campaign signatures.
Keep the plugin's protocol library private and export the identity accessors individually from `Infector.Plugin`.

## Alternatives

Cabal module reexports preserve type identity, but cabal-install 3.16.1.0 loses the private component's Haddock interface.
Exposing both packages' protocol modules would give clients two definitions of each type with the same module name.

## Consequences

A client can construct and inspect campaign values, and each public protocol module has its own Hackage page.
Changes to the exposed types affect the public API.

## Confirmation

A separate package must parse an ID, replay it, and inspect the plugin identity using the two main libraries.
The documentation archives must link to the mutation ID and both identity accessors.
Revisit the exports if the packages share an installed protocol unit.

[Cabal library module reexports](https://cabal.readthedocs.io/en/3.16/cabal-package-description-file.html#pkg-field-library-reexported-modules) and [the sublibrary Haddock path issue](https://github.com/haskell/cabal/issues/11475)
