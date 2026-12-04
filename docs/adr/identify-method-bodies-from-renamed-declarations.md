---
status: proposed
date: 2026-12-04
---

# Identify method bodies from renamed declarations

## Context

The equality instance for [Parsec errors](https://github.com/haskell/parsec/blob/6845fdd1cad92717f6a03cf3975b16c3ec7727cd/src/Text/Parsec/Error.hs#L168-L172) compares both the position and the messages.
GHC wraps an [instance method](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/Tc/TyCl/Instance.hs#L2033-L2083) in nested type and dictionary abstractions.
Stopping at the second abstraction hides the comparison.

## Decision

Use GHC's [renamed declarations](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/GHC/Driver/Plugins.hs#L309-L321) to associate each written method with its class or instance head.
Match the selector on the first [method equation](https://github.com/ghc/ghc/blob/ghc-9.14.1-release/compiler/Language/Haskell/Syntax/Expr.hs#L876-L904) by name and source location after typechecking.
Traverse its equations through the enclosing abstractions and keep generated method bodies out of the report.

## Alternatives

The method name alone loses the distinction between two instances in one module.
Counting abstraction layers depends on the method signature and compiler version.

## Consequences

The plugin retains renamed declarations until it inspects the typechecked module.
The declaration path can identify `instance Eq ParseError` and `==` while the source edit still determines the mutant ID.

## Confirmation

Compare the class default and explicit instance methods with compiled patches at both optimization levels.
Check Parsec errors with matching and differing positions and messages.
Reconsider the source index if GHC stops preserving the selector location on a method equation.
