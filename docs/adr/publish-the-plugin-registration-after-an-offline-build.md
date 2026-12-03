---
status: proposed
date: 2026-12-04
---

# Publish the plugin registration after an offline build

## Context

GHC loads the plugin through a package database whose registrations can contain absolute build paths.
Concurrent first runs and a terminated build must leave a usable path for the next campaign.

## Decision

Read `compiler.path` and `compiler.abi-tag` from the output of `cabal path --compiler-info --output-format=json`.
Key the cache by the tag and bundled sources, and build in a private directory under the key.
Use an operating system lock for the key and publish a link to the completed attempt after checking its registration.
Build offline with a repository-free configuration and the selected compiler.

## Alternatives

Renaming the completed build directory can invalidate the absolute paths recorded by Cabal.
Using a single directory for every attempt lets a child of an interrupted process write into its successor's build.

## Consequences

Published build paths remain stable across campaigns.
An abrupt termination can leave an unpublished directory that consumes disk space.
Reconsider the directory layout if Cabal provides relocatable in-place registrations.

## Confirmation

Use Cabal to test cold and warm runs, concurrent builds, and a retry after interruption.
Verify that the installed executable can load the published registration in an independent project.
