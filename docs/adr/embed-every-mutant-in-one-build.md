---
status: proposed
date: 2026-11-30
---

# Embed every mutant in one build

## Context

A mutant that exists only as a source edit costs one compilation, and a Haskell project with thousands of mutants can't afford thousands of builds.
The decisive constraint is a campaign cost of one build plus test time.

## Decision

The plugin compiles every validated mutant into one instrumented build, each behind its own guard, and each test process activates at most one mutant.
`sydtest-mutation-plugin` already embeds all mutants of a Haskell project in one build.

## Alternatives

Rebuilding per mutant, as the `--exec` mode of `mutaskell` does, yields an ordinary binary for every mutant but multiplies compile time by the mutant count.
Interpreting one module avoids the rebuilds but confines a run to that module.

## Consequences

Neutrality and fidelity become obligations of the instrumentation, not properties of an ordinary compilation.
Guards add compile time and code size to every instrumented module.

## Confirmation

Experiment 2 activated each mutant of one build through the environment.
Compiling 5,000 sites took 2.2 times as long at `-O1`, 4.5 at `-O0`.
End-to-end tests must show one `cabal` call per campaign.
Reconsider if compile time exceeds three times the plain build at the default `-O1`.
