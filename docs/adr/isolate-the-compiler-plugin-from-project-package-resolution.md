---
status: proposed
date: 2026-12-05
---

# Isolate the compiler plugin from project package resolution

## Context

The [shared library loader](load-the-registered-library-when-a-project-defines-the-plugin-module.md) still added the plugin's package database to the project.
With the same Cabal unit ID in both databases, a test imported the cache's module and lost a function from its own library.
In Infector's release rehearsal, all 211 plugin protocol tests passed while tracing zero mutation sites.

## Decision

Read the plugin's shared library path from the requested registration and pass it to GHC through [the external plugin option](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/extending_ghc.html).
Let Cabal supply the project's package databases throughout compilation and linking.

## Alternatives

A module name check misses packages that share a unit ID under different module names.
Reordering the databases would still let an unrelated registration supply a dependency.

## Consequences

Every campaign needs the registered shared library for the selected compiler.
The instrumented build keeps the project's dependency choices even when a supplied plugin database contains other packages.

## Confirmation

Run a project with the plugin's unit ID with matching and distinct module names.
Check mutation verdicts and trace the protocol tests in the Linux self-campaign.
