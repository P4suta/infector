---
status: proposed
date: 2026-11-30
---

# Switch at the function head

## Context

Without an active mutant, the instrumented program must keep its values, exceptions, and termination.
The decisive constraint is that the switch never copies an operand.

## Decision

The switch replaces the smallest function-valued piece, the occurrence node, so `a + b` becomes `(if g then (-) else (+)) a b`.
A generated-span parenthesis around the original keeps coverage data unchanged.
Condition negation uses `not` or `id`, statement deletion puts `const id` at the head, and literals switch as leaves.
Mutants that share a site nest their conditionals.
Each operand appears once, so evaluation order and sharing stay as written.

## Alternatives

Switching the whole expression, `if g then a - b else a + b`, is simpler to generate.
It copies both operands, so nested mutation sites double the code at every level and repeat their guards.

## Consequences

Every catalog operator needs a function-valued head or, like `negation-removal` on `NegApp`, a rule of its own.

## Confirmation

Experiment 2 switched `+` to `-` in infix, prefix, section, and point-free uses, kept an unused operand unevaluated, and left coverage unchanged.
Eight switched programs pass the neutrality sweep.
Other forms remain unbuilt.
Reconsider if a desired operator lacks a function-valued form.
