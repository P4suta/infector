---
status: proposed
date: 2026-11-30
---

# Classify unverifiable runs as inconclusive

## Context

Timeouts, output floods, and missing activation leave a run's verdict unverified.
The decisive constraint is a score that counts only verified outcomes.

## Decision

`timeout`, `output limit`, and `not activated` count neither as killed nor as survived.
Exit status 2 reports them when the definitive results pass.
When suites disagree, precedence runs killed, timeout, output limit, not activated, survived.
The engine confirms a timeout seen under parallel load in an exclusive phase.

## Alternatives

Counting a timeout as detected, as Stryker's score does, credits tests whose mutant loops forever.
A load spike can also cause a timeout, and the score can't tell the two apart.

## Consequences

A complete campaign can end with exit status 2, and users must inspect inconclusive mutants.

## Confirmation

Not yet run: pure tests check the precedence order, deadline decisions just before, at, and after the boundary, and the exclusive timeout confirmation.
Reconsider if inconclusive results routinely exceed a small share of mutants.
