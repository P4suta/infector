---
status: proposed
date: 2026-11-30
---

# Drive the user build with compiler flags alone

## Context

The plugin must enter a build whose `.cabal` and project files infector may not edit.
The decisive constraint is that nothing outside `dist-infector` changes.

## Decision

One `cabal test` invocation passes `-package-db`, `-plugin-package-id`, `-fplugin`, `-fplugin-opt`, and `-fplugin-trustworthy`, each as its own `--ghc-option=`.
It also passes `--builddir=dist-infector` and `--test-wrapper`, which captures the test environment in the same invocation.
Cabal 3.16 applies command-line compiler options to local packages only, so Hackage dependencies keep their store builds.

## Alternatives

A generated project file passed with `--project-file` states the configuration explicitly and remains the fallback.
Editing the user's `cabal.project` breaks the contract.

## Consequences

The flag strings must stay byte-identical between invocations, or Cabal reconfigures and rebuilds.

## Confirmation

Not yet run: an experiment injects a no-op plugin and checks option scope, flag syntax, rebuild behavior, and the source path the plugin receives.
Reconsider if any result contradicts the source reading.
