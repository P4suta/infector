---
status: proposed
date: 2026-12-02
---

# Scan the freeze file offline with osv-scanner

## Context

No check compares `cabal.project.freeze` with the Haskell security advisories.
The verdict changes whenever an advisory appears, so it can't gate `check`.

## Decision

`repository-gates advisories` runs `osv-scanner` at the version that `mise.toml` pins, with `--offline` on every scan.
It refreshes the database below `dist-newstyle` and requires the known advisory in a rejecting fixture.
It then scans the freeze file and compares the scanned packages with the pins.
`osv-scanner.toml` ignores `HSEC-2023-0007`, which no release of base fixes, and the lint gate refuses `readFloat` with every parser of the class `Read`.

## Alternatives

cabal-audit has no versioned release and plans with the solver instead of reading the freeze file.
hsec-tools reads no freeze file.
Grype and Trivy hold no Haskell advisories.

## Consequences

The scan misses advisories on cabal-install and on system libraries, and it reaches the compiler only through the package `ghc`.
Its database is only as fresh as the last refresh, which needs the network.

## Confirmation

The policy suite pins each step with recorded scans, and a stand-in scanner pins `--offline`, the order, and the database's path.
Reconsider when cabal-audit publishes a release that reads the freeze file.
