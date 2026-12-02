---
status: proposed
date: 2026-11-30
---

# Support one compiler release behind a compatibility library

## Context

The `ghc` library changes its interface with every major release, and the plugin depends on its typechecked tree, desugarer, and Lint.
The decisive constraint is behavior confirmed by tests on each supported release.

## Decision

GHC 9.14.1 comes first.
Only the internal `ghc-api` library depends on the `ghc` package, with one source directory per GHC series.
The public plugin library and the CLI never depend on `ghc`.
Another series joins by adding a source directory that passes the same conformance tests.

## Alternatives

Supporting GHC 9.10 through 9.14 from the start reaches more users but multiplies unconfirmed assumptions before the first one holds.
Conditional compilation in one tree spreads version differences across every module.

## Consequences

Projects on older compilers wait for their series.
Without `ghc`, one CLI executable serves every supported series.

## Confirmation

A public library without `ghc` loaded in experiment 6 and defined `plugin` through `mkPlugin` in experiment 7.
`repository-gates check` refuses direct `ghc` entries outside `ghc-api` and the in-process plugin suite.
Not yet run: release-gate conformance tests on every series.
Reconsider when the current Stackage Long Term Support snapshot uses a series without a source directory.
