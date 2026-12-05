---
status: proposed
date: 2026-12-05
---

# Load the registered library when a project defines the plugin module

## Context

GHC can resolve `-fplugin=Infector.Plugin` to the current source module.
An unrelated Cabal library with that module name and Infector's own release archives both reproduced the build failure.

## Decision

Use the registered shared library when a local component declares the plugin module.
Read its directory and library name from the requested unit's registration.
Pass the exact file, unit, module, and session to GHC through its [external plugin option](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/extending_ghc.html).

## Alternatives

Renaming the module with `-plugin-package-id` loaded a unit from the Cabal store.
Renaming failed when both builds used the same local unit ID.
A separate loader package would add another build to support a name collision.

## Consequences

Normal projects keep their existing GHC options.
The exceptional path depends on a shared library for the supported compiler and platform.

## Confirmation

Build a Cabal library named `Infector.Plugin` and verify a surviving and a killed comparison.
Run Infector on its own packages in a private PID namespace.
Reconsider direct loading if GHC adds unit-qualified plugin module lookup.
