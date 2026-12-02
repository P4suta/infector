---
status: proposed
date: 2026-11-30
---

# Write project automation in Haskell

## Context

The repository needs gates for formatting, lint, missing signatures, forbidden imports, and `.cabal` layout.
The decisive constraint is automation that the project's existing toolchain type-checks and tests.

## Decision

Project-specific automation is Haskell code built with the pinned GHC.
Each `mise` task stays a thin call into that code or into a pinned tool.

## Alternatives

Shell or Python scripts start faster but add a second language and runtime to every contributor's setup.
A Rust tool adds a second compiler toolchain.

## Consequences

Automation compiles before it runs, which slows the first gate run on a clean machine.

## Confirmation

`repository-gates`, built from `policy/` with the pinned GHC, runs the ten gates, and the `mise` tasks run only that command and `cabal test`.
`mise run test` runs the fast policy suite's 394 passing tests, which show that every gate except `warnings` refuses its rejected fixtures under `policy/fixtures` and accepts its accepted ones.
`mise run e2e` runs the end-to-end policy suite's 48 passing tests, which show the same for `warnings`.
They also show that the compiled command accepts an unmodified copy of the repository's gate inputs.
Reconsider if compiling the automation dominates the fast gate.
