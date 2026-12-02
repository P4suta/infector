---
status: proposed
date: 2026-11-30
---

# Drive the user build with compiler flags alone

## Context

The plugin must enter a build whose `.cabal` and project files stay unedited.
The decisive constraint is that nothing outside `dist-infector` changes.

## Decision

One `cabal test` invocation passes `-package-db`, `-plugin-package-id`, `-fplugin`, `-fplugin-opt`, and `-fplugin-trustworthy`, each as its own `--ghc-option=`.
It passes `--builddir=dist-infector` and `--test-wrapper`, which captures the test environment.
Cabal 3.16 applies command-line compiler options to local packages only, so Hackage dependencies keep their store builds.

## Alternatives

A generated `--project-file` states the configuration and remains the fallback.
Editing the user's `cabal.project` breaks the contract.

## Consequences

The flags change only with the mutable set or the plugin entry, and each change rebuilds every local module.
A user's `package` stanza follows command-line options and can turn the plugin off, so the manifest check names that cause.

## Confirmation

In experiment 3, each `--ghc-option=` reached every local component but no store package.
A changed `-fplugin-opt` recompiled every module, in compile-suite sessions too.
Experiment 6 needed no other flag for a three-library plugin.
The acceptance test found the fixture unchanged outside `dist-infector` after one plugin-loading invocation.
Fixtures must still show the `package` stanza diagnostic.
Reconsider if Cabal changes option scope or order.
