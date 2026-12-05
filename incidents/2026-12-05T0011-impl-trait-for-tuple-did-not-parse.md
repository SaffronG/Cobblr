# `impl Trait for (int, bool)` did not parse

- **Found:** 2026-12-05, while adding traits (Phase 3d)
- **Fixed in:** `44726ca` (2026-12-05 00:11)
- **Area:** grammar (`src/cobblr.lalrpop`)
- **Severity:** medium (agreed design not expressible)

## Symptom
``error[E0101]: unexpected `(` `` after `for`.

## Cause
The target of a trait impl was a `NamedType`, so tuples and references,
which the design allows, could not be written.

## Fix
The target is any `TypeExpr`. Inherent `impl` blocks still take a named
type, as they only apply to the program's own structs and enums.

## Test
`tests/run/traits.cblr`
