---
status: proposed
date: 2026-12-04
---

# Verify source patches through the C preprocessor

## Context

The two builds of `Data.Set.Internal` both use the C preprocessor.
Comparing the entire compiler buffer with the source rejects the written addition in `lookupIndex`.
A macro can also change the meaning of a replacement whose original token has the expected coordinates.

## Decision

Match the compiler buffer offset, logical file, line, and source text at each candidate.
Preprocess a temporary copy with the proposed edit and the module's compiler options.
Accept the edit when the resulting lines and locations agree with the original compiler input patched at the matched token.

## Alternatives

A matching token alone permits a replacement that names a macro.
Rebuilding every mutant would check the edit at the cost of compiling a separate program for each candidate.

## Consequences

An unchanged source line can contribute a mutant even when other lines depend on macros.
An eligible candidate in a preprocessed module costs another preprocessing pass.

## Confirmation

The compiler fixtures compare active switches with plain builds of patched source.
The upstream test exercises the addition in both builds of the set module.
Reconsider the extra preprocessing pass if GHC exposes equivalent token provenance.

[GHC preprocessing options](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/phases.html#options-affecting-the-c-pre-processor)
