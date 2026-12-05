---
status: proposed
date: 2026-12-05
---

# Record mutation manifests in GHC interfaces

## Context

Cabal can rebuild a module with `-fclear-plugins` and keep its previous mutation manifest.
The source and session still match, so Infector reported two uninstrumented comparisons as unreachable.

## Decision

Register each manifest as a file dependency of the module that produced it.
Accept its mutations only when the current interface records its path and content fingerprint in a [GHC file dependency](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/Unit/Module/Deps.hs#L342-L350).
Use the pinned compiler's `--show-iface` output to keep the CLI independent of the `ghc` library.

## Alternatives

Cabal's build information omitted a package-level compiler option in the reproducer.
Timestamps don't identify which manifest a compiler invocation produced.
Forcing recompilation on every run would discard the warm build.

## Consequences

GHC can rebuild an instrumented module when its manifest changes or disappears.
Reading interfaces adds work to the CLI for each current manifest.

## Confirmation

Run a campaign before clearing plugins, after clearing them, and after restoring them in the same build directory.
Check that a matching interface permits both reached and unreachable mutants.
Reconsider the reader if GHC exposes a batch interface query.
