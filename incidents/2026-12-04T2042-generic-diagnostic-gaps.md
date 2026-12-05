# Generic code: missing, cascading and misleading errors

- **Found:** 2026-12-04, while adding generics (Phase 3c)
- **Fixed in:** `76aac3d` (2026-12-04 20:42)
- **Area:** type checker
- **Severity:** medium (one wrong program accepted by the checker)

## Symptom
1. `fn same<T>(a: T, b: T) -> bool { a == b }` was accepted, though `T` may
   not be comparable.
2. `let e: Option<int, int> = None;` reported a second, cascading E0226 on
   `None`.
3. `let g: int<bool> = 5;` said "generic types are not supported yet".
4. `l < m` with `i32` and `i64` lost its "convert it with `as i32`" hint
   after comparisons began looking through references.

## Fix
1. Comparing a type parameter needs `PartialEq` (later a bound, in traits).
2. Say nothing more when the expected type is already an error.
3. `` `int` takes no type arguments ``.
4. The comparison path adds the same conversion hint.

## Test
`tests/check/generics.cblr`, `tests/check/booleans.cblr`
