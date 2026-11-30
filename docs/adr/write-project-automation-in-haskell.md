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

Not yet run: once `mise run check` exists, it must refuse every rejecting fixture under `policy/fixtures`, one for each gate.
Reconsider if compiling the automation dominates the fast gate.
