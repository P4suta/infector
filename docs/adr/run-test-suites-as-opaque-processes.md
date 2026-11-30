---
status: proposed
date: 2026-11-30
---

# Run test suites as opaque processes

## Context

Haskell test frameworks differ, and the contract promises any `exitcode-stdio-1.0` suite without test-code changes.
The decisive constraint is independence from every framework.

## Decision

The engine treats each suite executable as an opaque process whose exit status zero means pass.
Each run gets a fresh process group, input from `/dev/null`, separate output files, and its own `TMPDIR` and `HPCTIXFILE`.
The working directory, arguments, and environment come from the `--test-wrapper` capture.

## Alternatives

Adapters for tasty and hspec could run single test cases and cut run time, but they cover only those frameworks.
They stay planned as optional layers over suite-level runs.

## Consequences

Each mutant reruns whole suites until one kills it, so campaign time grows with suite duration.

## Confirmation

Not yet run: process contract tests check arguments, working directory, environment, removal of inherited `INFECTOR_` variables, exit statuses, signals, and termination of grandchild processes.
Reconsider if suite duration dominates campaigns on real projects.
