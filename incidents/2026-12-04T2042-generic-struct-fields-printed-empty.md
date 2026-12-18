# Generic struct fields printed as nothing

- **Found:** 2026-12-04, while adding generics (Phase 3c)
- **Fixed in:** `76aac3d` (2026-12-04 20:42)
- **Area:** codegen, struct print helper
- **Severity:** high (wrong output, silently)

## Symptom
`println("{}", Pair::new(1, 7))` printed `Pair { left: , right:  }`.

## Cause
The print helper took field types from the struct's declaration, which for
`Pair<T>` is `T`. Printing a type parameter emits nothing.

## Fix
Use the field types for the struct's type arguments (`Types::fields`).

## Test
`tests/run/generics.cblr`
