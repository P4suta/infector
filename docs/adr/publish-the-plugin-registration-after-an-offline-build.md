---
status: proposed
date: 2026-12-04
---

# Publish the plugin registration after an offline build

## Context

GHC loads the plugin through a package database whose registrations can contain absolute build paths.
Concurrent first runs and a terminated build must leave a usable path for the next campaign.

## Decision

Query the project's compiler path and ABI tag with Cabal and build the bundled sources in a private attempt directory under the cache key.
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

Exercise cold and warm runs, concurrent construction, and a retry after interruption against Cabal.
Verify that the installed executable can load the published registration in an independent project.
