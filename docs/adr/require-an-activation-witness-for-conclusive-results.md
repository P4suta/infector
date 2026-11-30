---
status: proposed
date: 2026-11-30
---

# Require an activation witness for conclusive results

## Context

Setting `INFECTOR_ACTIVE` doesn't prove that the mutant ran.
A test can clear the environment, and reachability can vary between runs.
The decisive constraint is that every conclusive result rests on observed activation.

## Decision

The guard that becomes true writes a witness file.
`killed` needs a failing run with a witness, and `survived` needs a passing run with a witness in every reaching suite.
A failing run without a witness doesn't count as `killed`, and the suite chain continues.
No witness at all yields the inconclusive `not activated`.

## Alternatives

Trusting the baseline reach set saves the witness check.
It turns an unactivated pass into a false `survived` and an unrelated failure into a false `killed`.

## Consequences

Results gain an inconclusive class, and every run creates its own trace directory.

## Confirmation

In experiment 2, only the guard that became true left a witness file.
An end-to-end fixture whose test clears `INFECTOR_ACTIVE` before the mutation site must still yield `not activated` and exit status 2.
Pure classification tests check that a failure without a witness never yields `killed`.
Reconsider if `not activated` dominates results on real projects.
