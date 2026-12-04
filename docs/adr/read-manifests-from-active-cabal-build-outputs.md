---
status: proposed
date: 2026-12-04
---

# Read manifests from active Cabal build outputs

## Context

Cabal keeps the default and unoptimized builds in different directories below the same package directory.
Both builds can use the same source bytes and unit ID with different conditional imports.

## Decision

Read the build plan after Cabal finishes.
Search the `build` directory of each local test suite and every local unit it needs.
The dependency closure includes build tools.
Start at the campaign build tree and follow only the paths to those output directories.
Keep the session digest, source hash, and agreement checks for manifests within the selected outputs.

## Alternatives

Walking a whole unit directory includes cached configurations nested below it.
Choosing the newest manifest by timestamp can discard a current copy of a module in another unit.

## Consequences

Changing optimization or selecting a different component can reuse the existing build tree.
The adapter skips symbolic links below the tree root.

## Confirmation

Switch a conditional import and the optimization setting together, then restore the initial configuration.
Each campaign must measure the comparison that its own build can execute.
