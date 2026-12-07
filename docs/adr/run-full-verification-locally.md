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

One required GitHub Actions job checks formatting, lint, workflow security, and the report schema.
It verifies that both versioned source archives contain the plugin description.
Changes to package metadata or policy also run the local checks for component dependencies, test suite membership, and dependency advisories.
Scan existing pins daily on the default branch for newly published advisories.
Run compilation, proofs, end-to-end tests, and compiler compatibility locally.

## Alternatives

Running every suite on Linux gives each pull request an independent build, even for changelog edits.

## Consequences

Ordinary changes use standalone tools on GitHub.
Contributors test behavior locally and run `mise run check:local` for release candidates.

## Confirmation

Time the required job.
Check that forbidden dependencies, unlisted suites, and vulnerable pins fail, and that changelog edits skip the package checks.
Reconsider the split if a recurring defect depends on the hosted Linux environment.
