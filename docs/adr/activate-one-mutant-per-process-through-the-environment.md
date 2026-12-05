---
status: proposed
date: 2026-11-30
---

# Activate one mutant per process through the environment

## Context

Infector must reach every guard in an unmodified `exitcode-stdio-1.0` suite.

## Decision

`INFECTOR_ACTIVE=<id>` activates one mutant for the whole process.
`INFECTOR_TRACE=<directory>` records each reached id in an empty file during baseline runs and only the active id during mutant runs.
Writers that encounter a lock conflict share the existing regular marker.
With neither variable set, a guard is `False`.

## Alternatives

Command-line arguments collide with each framework's own parser.
GHC permits one writing handle per file within a process, including when separate guards share an id.

## Consequences

Tests can clear the environment, so conclusive results require a witness.
Every mutant run pays one process start.

## Confirmation

Experiment 2 recorded both marker sets and exercised 200 guards across two threads.
The containers IntMap suite exposed overlapping writes to one id.
The acceptance test replays a killed mutant and its passing baseline.
Reconsider if process start-up dominates campaign time.
