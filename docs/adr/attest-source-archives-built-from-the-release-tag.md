---
status: proposed
date: 2026-12-10
---

# Attest source archives built from the release tag

## Context

A release attaches both source archives and uploads the same bytes to Hackage.
Nothing records which revision and workflow produced them or which dependencies the checks used.

## Decision

A manual workflow dispatched on the tag builds both archives with read-only access, so the provenance names the tag's commit.
`repository-gates release-assets` resolves each shipped closure with `cabal freeze`, describes it with `syft` as CycloneDX, and validates it with `cyclonedx-cli`.
The CLI's bill lists the plugin it bundles.
A separate job attests provenance and each bill, and a job in the `release-assets` environment attaches them to the draft release.
The attested archives must equal a local build.

## Alternatives

Attesting a local build needs a workflow identity that a laptop lacks.
Scanning the root freeze file lists policy and test dependencies that no archive ships.

## Consequences

The tag freezes its copy of the workflow, and a dry run skips the attestations.
The Actions allowlist needs three actions, and the environment needs reviewers.

## Confirmation

The gates suite rejects mismatched and incomplete bills.
`cabal sdist` produced identical bytes on macOS and Linux.
Reconsider if a dispatched archive differs from the local one.
