# Wrong note for a duplicate type; comparison errors reported twice

- **Found:** 2026-12-04, while adding structs (Phase 2b)
- **Fixed in:** `525d12b` (2026-12-04 20:04)
- **Area:** type checker, E0202 and E0224
- **Severity:** low (misleading diagnostics)

## Symptom
1. Declaring `struct Point` twice said "a struct and an enum cannot share a
   name", which is wrong for two structs.
2. `fine == fine` on a struct without `PartialEq`, and `t < t` on a tuple,
   were each reported once per operand.

## Cause
1. The note was chosen for any duplicate that was not a built-in name.
2. The checks ran inside the per-operand closure of `infer_operands`.

## Fix
1. Point at the first definition with a secondary label instead.
2. Check tuples, structs and enums once, on the two operands' joined type.

## Test
`tests/check/structs.cblr`
