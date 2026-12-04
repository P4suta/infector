---
status: proposed
date: 2026-12-04
---

# Group pattern binders in declaration paths

## Context

A [Haskell pattern binding](https://www.haskell.org/onlinereport/haskell2010/haskellch4.html#x10-830004.4.3) can define two values with one right-hand side.
The [sequence chunk calculation](https://github.com/haskell/containers/blob/953428ad079d5708df696442f9bdeaccd1acfc6c/containers/src/Data/Sequence/Internal.hs#L4022-L4032) binds the prefix and suffix together.

## Decision

Visit the guards, results, and local declarations of a source pattern binding.
Keep its pattern and evaluation order.
Record the [term binders that GHC collects](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/Hs/Utils.hs#L1221-L1248) as one path component in pattern order, separated by commas.
A binding without names inherits its enclosing declaration path.
Skip an unnamed top-level binding and a binding with compiler-generated names.

## Alternatives

Choosing the first binder assigns the shared expression to one value.
Copying the pattern text into the path would include constructor syntax, comments, and view expressions.

## Consequences

A mutation in the split point appears under `chunksOf` and `most, end`.
Mutant IDs still depend on the source edit.

## Confirmation

Compare active switches with compiled patches for constructor and tuple bindings.
Check lazy and strict demand and the public sequence property.
Reconsider the path format if a consumer needs to select one binder by name.
