---
status: proposed
date: 2026-11-30
---

# Validate each candidate before embedding

## Context

A replacement that looks well typed in source can still produce ill-typed Core, for example through class dictionaries.
The decisive constraint is that no candidate ever breaks the user's build.

## Decision

The plugin desugars the original fragment and each replacement alone, runs Core Lint on both, and requires `eqType` on their Core types.
Any diagnostic or exception rejects the candidate with a reason in the manifest.
All occurrences of one mutant id pass, or the plugin rewrites none.
The GHC 9.14.1 source shows that `hsWrapperType` alone ignores dictionary arguments.

## Alternatives

Comparing source types is cheaper but misses dictionary mismatches.
Compiling each mutant on its own catches every error but returns to one build per mutant.

## Consequences

Each candidate costs a desugaring and a Lint pass.

## Confirmation

Not yet run: the plugin tests compile fixtures with `-dcore-lint`, and a canary test checks that an invalid replacement bypassing validation fails compilation, which proves Lint active.
Reconsider if validation breaks the compile-time budget.
