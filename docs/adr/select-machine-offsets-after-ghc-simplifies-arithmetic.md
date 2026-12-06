---
status: proposed
date: 2026-12-06
---

# Select machine offsets after GHC simplifies arithmetic

## Context

Switching arithmetic duplicates operand unboxing and result boxing.
Across 5,000 sites, median compilation time reached 2.997 times the ordinary build.

## Decision

Once GHC exposes primitive addition and subtraction, select a signed literal and perform the original operation once.
Require identical variables, constructors, and literals across alternatives.
Force the guard first and preserve self-negating literals.
Wrap negation at the target word size.
[GHC arithmetic](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/bugs.html#ghc-s-interpretation-of-undefined-behaviour-in-haskell-98-and-haskell-2010), [unsigned arithmetic](https://www.haskell.org/onlinereport/haskell2010/haskellch23.html), and [Core plugins](https://downloads.haskell.org/ghc/9.14.1/docs/users_guide/extending_ghc.html#core-plugins-in-more-detail).

## Alternatives

A shared boxed operator reduced compilation time further but added 960 MB of allocation in 30 million calls from another module.
Keeping both arithmetic branches preserves specialization and duplicates their machine code.

## Consequences

GHC retains an inlineable arithmetic operation for downstream callers.
Each site retains its guard and mutation ID.

## Confirmation

Compile the 5,000-site benchmark and inspect the signed and unsigned offsets at machine bounds.
Compare active and inactive results and measure allocation in a compiled client module.
Revisit the transformation when GHC changes its primitive arithmetic or simplification pipeline.
