---
status: proposed
date: 2026-11-30
---

# Switch at the function head

## Context

Inactive switches must preserve values, exceptions, and termination without copying operands.

## Decision

Switch the function head so `a + b` becomes `(if g then (-) else (+)) a b`.
A parenthesis with a generated span excludes the switch's branch from GHC's coverage map.
Condition negation uses `not` or `id`, statement deletion uses `const id`, and literals switch as leaves.
Mutants at one site nest conditionals within the head.

## Alternatives

Switching whole expressions is simpler to generate but copies both operands and doubles nested sites at each level.

## Consequences

Operators without a function head need a separate rule, as for `NegApp`.
At `-O1`, a runtime switch can prevent GHC from merging repeated coverage ticks.

## Confirmation

Experiment 2 covered infix, prefix, section, and point-free uses and preserved operand laziness.
Compiler tests compare source boxes and their coverage with ordinary builds at `-O0` and `-O1`.
They also compare execution counts at `-O0`.
Reconsider if a desired operator lacks a function-valued form.
