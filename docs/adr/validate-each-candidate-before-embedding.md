---
status: proposed
date: 2026-11-30
---

# Validate each candidate before embedding

## Context

A replacement that looks well typed in source can still produce ill-typed Core, for example through class dictionaries.
The decisive constraint is that no candidate ever breaks the user's build.

## Decision

The plugin desugars the original fragment and each replacement alone, runs Core Lint on both with each fragment's free variables in scope, and requires `eqType` on their Core types.
Any diagnostic or exception rejects the candidate with a reason in the manifest.
All occurrences of one mutant id pass, or the plugin rewrites none.
The GHC 9.14.1 source shows that `hsWrapperType` alone ignores dictionary arguments.

## Alternatives

Comparing source types is cheaper but misses dictionary mismatches.
Compiling each mutant on its own catches every error but returns to one build per mutant.

## Consequences

Each candidate costs a desugaring and a Lint pass.

## Confirmation

In experiment 2, only Lint rejected the `/` and `<` replacements of `+` and `==`, only `eqType` rejected `negate`, and `-` passed.
An unvalidated ill-typed rewrite failed only under `-dcore-lint`, also in experiment 5 and in the compile suite's canary.
Validating 10,000 candidates took under 40 ms.
Plugin tests must still repeat the `eqType` checks.
Reconsider if validation breaks the compile-time budget.
