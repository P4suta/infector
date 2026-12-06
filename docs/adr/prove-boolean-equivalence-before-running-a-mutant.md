---
status: proposed
date: 2026-12-06
---

# Prove Boolean equivalence before running a mutant

## Context

Swapping the outer connective in `False && (p && False)` preserves the truth table but can force `p`.
[Haskell 2010 specifies short-circuit evaluation](https://www.haskell.org/onlinereport/haskell2010/haskellch9.html).

## Decision

Compare results and first demands under every Boolean assignment.
Rocq checks preservation of values, synchronous exception payloads, and divergence.
[Rocq generates the Haskell checker and scheduler](https://rocq-prover.org/doc/V9.1.1/refman/addendum/extraction.html).

The compiler adapter identifies Prelude operations and shared local variables by GHC identity before instrumentation.
It replaces every occurrence of one mutant together.
Each compilation unit must supply proof inputs through its interface-verified manifest.

## Alternatives

Measuring every mutant costs launches even for identical behavior.
Truth tables miss changes in demand.

## Consequences

The model assumes pure sequential evaluation and stable inputs.
Rules, instrumentation, unsupported syntax, and expressions exceeding 64 nodes or eight variables require measurement.

## Confirmation

Compare direct edits at `-O0` and `-O1` and count suite launches.
Revisit the boundary when a compiler form changes observable demand.
