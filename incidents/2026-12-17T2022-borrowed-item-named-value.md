# Borrow errors called a borrowed item `value`

- **Found:** 2026-12-17, while adding `&mut` slices (Phase 4e)
- **Fixed in:** `1275b28` (2026-12-17 20:22)
- **Area:** borrow checker messages (`src/borrows.rs`)
- **Severity:** low; present since Phase 4b

## Symptom
```
let first = &v[0];
            ----- `value` is borrowed here
```

## Cause
The function naming places in messages knew variables, fields and
dereferences, but not indexes, which fell back to `value`.

## Fix
An item is named `v[_]`, as Rust does: one loan stands for any item.

## Test
`tests/check/vec_borrows.cblr`, `tests/check/mut_slice_borrows.cblr`
