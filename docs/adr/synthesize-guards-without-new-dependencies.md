---
status: proposed
date: 2026-11-30
---

# Synthesize guards without new dependencies

## Context

Guards read the environment and write trace files.
The decisive constraint is that the user's packages gain no dependency and no `.cabal` edit.

## Decision

Each guard is a top-level `Bool` binding that GHC never inlines and evaluates at most once.
Its right-hand side refers only to `ghc-internal` entities such as `lookupEnv`, `unsafePerformIO`, and `writeFile`.
In GHC 9.14.1, `ghc-pkg field base depends` lists `ghc-internal`, so no package gains a dependency.
The module `Infector.Ghc.Switch` owns the synthesis.

## Alternatives

A runtime package gives guards ordinary source code but needs a `build-depends` entry in every instrumented package.
A per-module C stub avoids that entry but adds foreign calls and a C toolchain.
Both stay fallbacks behind the same module.

## Consequences

The plugin builds Core by hand and relies on `ghc-internal` names that can move between GHC releases.

## Confirmation

Not yet run: an experiment compiles a module with one guard and one switch under `-dcore-lint` at each optimization level, inlines across modules, and links the result.
Reconsider if any step fails, and switch the synthesis to a fallback.
