---
status: proposed
date: 2026-12-07
---

# Resolve the plugin library with the project compiler

## Context

The CLI and the project can use different GHC releases.
The [registered plugin library](isolate-the-compiler-plugin-from-project-package-resolution.md) has the project compiler's version in its filename.

## Decision

Read the library directory and version from the selected [compiler settings](https://downloads.haskell.org/ghc/9.14.2/docs/users_guide/using.html#ghc-flag--info).
Use the registered directories and library names to locate the exact file.
Keep offline provisioning limited to tested GHC and cabal-install pairs.

## Alternatives

Using the CLI's build version misses a valid library from a different compiler.
Searching for a filename prefix can select a library that the project compiler can't load.

## Consequences

One executable can drive both supported toolchains.
A support change needs a campaign on the added pair.

## Confirmation

Run the CLI with a project compiler different from its build compiler.
Check a cold bundled build on both pairs and measure the compile budget on the selected release.
Revisit the filename lookup if GHC provides the registered shared object's complete path.
