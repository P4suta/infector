---
status: proposed
date: 2026-12-05
---

# Expose the protocol types used by campaign clients

## Context

A separate Cabal app ran a campaign and then failed to import the parser for a mutation ID.
Public campaign signatures also use protocol types for source paths, spans, manifests, sessions, source text, and JSON.

## Decision

Reexport the protocol modules that supply those public types from the main `infector` library under their existing names.
Expose the plugin identity fields and the build digest renderer through `Infector.Plugin`.
Each package keeps its private protocol component.

## Alternatives

Exposing both protocol components under their original module names would give clients two definitions of the same types from different Cabal units.
Copying the types into the public library would require conversions at the campaign and manifest boundaries.

## Consequences

A client can construct and inspect the values that the campaign accepts and returns.
The reexported modules become part of the public API.

## Confirmation

A separate package must parse an ID, replay it, and inspect the plugin identity using the two main libraries.
Revisit the exports if the packages share an installed protocol unit.

[Cabal library module reexports](https://cabal.readthedocs.io/en/3.16/cabal-package-description-file.html#pkg-field-library-reexported-modules)
