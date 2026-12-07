---
status: proposed
date: 2026-12-07
---

# Run full verification locally

## Context

The hosted end-to-end tests took 39 minutes on the first public revision.
The pre-push hook already runs the same suites locally.
Release Please opens routine version proposals that also need a required check.

## Decision

Use one required GitHub Actions job to check source formatting, lint, workflow security, and the report schema.
Build both source archives and confirm that each contains its plugin package description at the proposed version.
Run compilation, proofs, end-to-end tests, and compiler compatibility locally.

## Alternatives

Running every suite on a hosted Linux runner gives contributors an independent build of every pull request.
The cost applies even to a changelog or documentation change.

## Consequences

A passing hosted check covers the source archives and static checks.
Contributors run the relevant local suites for behavior changes and the full verification command for a release candidate.

## Confirmation

Time the required job on a pull request.
Check that a stale package version fails before a release.
Reconsider the split if a recurring defect depends on the hosted Linux environment.
