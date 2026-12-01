---
status: proposed
date: 2026-11-30
---

# Require an activation witness for conclusive results

## Context

Setting `INFECTOR_ACTIVE` doesn't prove that the mutant ran.
Tests can clear the environment, and reach can vary between runs.
The decisive constraint: every conclusive result rests on observed activation.

## Decision

The true guard writes a witness file.
`killed` needs a failing run with a witness, and `survived` a passing run with one in every reaching suite.
A failing run without a witness isn't `killed`, and the suite chain continues.
No witness at all yields the inconclusive `not activated`.

## Alternatives

Trusting the baseline reach set skips the check but turns unactivated passes into false `survived` and unrelated failures into false `killed`.

## Consequences

Results gain an inconclusive class and a trace directory per run.

## Confirmation

In experiment 2, only the guard that became true left a witness file.
The contract's two-suite run gave `not activated` to a mutant with a witness in one passing suite only, and ended a `killed` mutant's chain.
An end-to-end test that clears `INFECTOR_ACTIVE` before the site must still yield `not activated` and status 2.
Pure classification tests show that an unwitnessed failure never yields `killed`.
Reconsider if `not activated` dominates results on real projects.
