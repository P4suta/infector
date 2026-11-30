---
status: proposed
date: 2026-11-30
---

# Activate one mutant per process through the environment

## Context

Test suites are opaque executables that infector must run without changing test code.
The decisive constraint is a channel that reaches every guard in any `exitcode-stdio-1.0` suite.

## Decision

`INFECTOR_ACTIVE=<id>` activates one mutant for the whole process.
`INFECTOR_TRACE=<directory>` makes a guard create an empty file named after its id: every evaluated guard in the baseline, only the true guard otherwise.
With neither variable set, a guard is `False`.

## Alternatives

Command-line arguments collide with each framework's own parser.
A shared trace file fails because GHC permits one writing handle per file within a process.

## Consequences

A test that clears the environment never activates the mutant, so conclusive results need an activation witness.
Every mutant run pays one process start.

## Confirmation

In experiment 2, a baseline run left one file per evaluated guard, and an active run left only the active guard's file.
Two threads forcing 200 guards over 100 runs never hit a lock error.
The first end-to-end test must still show a captured suite failing with a killed mutant's id in `INFECTOR_ACTIVE` and passing without it.
Reconsider if process start-up dominates campaign time.
