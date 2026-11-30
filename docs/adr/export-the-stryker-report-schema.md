---
status: proposed
date: 2026-11-30
---

# Export the Stryker report schema

## Context

Mutation results need viewers and dashboards that infector doesn't build.
The decisive constraint is an existing, documented interchange format.

## Decision

Besides native JSON, infector writes Stryker's `mutation-testing-report-schema`, schema version `"2"`.
The mapping sends `killed` to `Killed`, `survived` to `Survived`, `not reached` to `NoCoverage`, and `ignored` to `Ignored`.
The three inconclusive states become `RuntimeError` with the reason in `statusReason`.
Stryker counts `Timeout` as detected, so this mapping keeps the schema score equal to the native score.

## Alternatives

A native format alone needs a new viewer.
Mapping `timeout` to `Timeout` matches the names but makes the schema score exceed the native score.

## Consequences

Three different causes share `RuntimeError`, and readers need `statusReason` to tell them apart.

## Confirmation

Not yet run: report tests validate the output with the published schema and compare its score with the native score.
Reconsider if the schema gains a status for unverified runs.
