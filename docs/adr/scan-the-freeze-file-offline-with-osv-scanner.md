---
status: proposed
date: 2026-12-02
---

# Scan the freeze file offline with osv-scanner

## Context

No check compares `cabal.project.freeze` with the Haskell security advisories.
The verdict changes whenever an advisory appears, so it can't gate `check`.

## Decision

`repository-gates advisories` runs the pinned `osv-scanner` with `--offline` on every scan.
The query of the version passes the flag too, after `--version`, the one order that the scanner accepts.
It refreshes the database below `dist-newstyle`, requires a known advisory in a rejecting fixture, scans the freeze file, and compares its packages with the pins.
`osv-scanner.toml` ignores the unfixed `HSEC-2023-0007`, and the lint gate refuses `readFloat` and the listed `Read` parsers of base by name.

## Alternatives

cabal-audit has no versioned release and plans with the solver instead of reading the freeze file.
hsec-tools reads no freeze file.
Grype and Trivy hold no Haskell advisories.

## Consequences

The scan misses cabal-install and system libraries and reaches the compiler only through the package `ghc`.
The database is as fresh as the last refresh, which needs the network.

## Confirmation

Recorded scans pin each step, and a stand-in scanner pins `--offline`, the order, and the database's path.
Reconsider when cabal-audit publishes a release that reads the freeze file.
