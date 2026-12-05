---
status: proposed
date: 2026-12-05
---

# Isolate the compiler plugin from project package resolution

## Context

The [shared library loader](load-the-registered-library-when-a-project-defines-the-plugin-module.md) added the plugin's database to the project.
Identical Cabal unit IDs made a test import the cached module.
All 211 protocol tests passed with zero traced sites.

## Decision

Pass the registered library to GHC through [the external plugin option](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/extending_ghc.html).
Let Cabal supply the project's package databases throughout compilation and linking.
Clearing the session option changes the [recompilation fingerprint](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/Iface/Recomp.hs#L408-L442) to GHC's value for a pure plugin.

## Alternatives

A module name check misses packages that share a unit ID under different module names.
Reordering the databases would still let an unrelated registration supply a dependency.

## Consequences

Every campaign needs the registered shared library for the selected compiler.
The project keeps its own dependencies.

## Confirmation

Test identical unit IDs with matching and distinct modules.
Check mutation verdicts and trace the protocol tests in the Linux self-campaign.
Switch instrumentation off and on without editing the source, then check the verdict after each build.
