# `f32` values would print the digits of their `f64` widening

- **Found:** 2026-12-04, while adding `f32`
- **Fixed in:** `36d4e5a` (2026-12-04 19:20), before it shipped
- **Area:** runtime (`print_shortest`)
- **Severity:** medium (wrong output), caught before release

## Symptom
Reusing `printf("%f")` would print `3e15 as f32` as `2999999980945408`,
the exact digits of the widened double, instead of `3000000000000000`.

## Cause
`%f` prints a double's exact decimal value, not the shortest digits that
identify the `f32`.

## Fix
Find the shortest digits that read back as the same `f32` (with `strtof`),
then place the decimal point in that digit string by hand, padding with
zeros.

## Test
`tests/run/f32.cblr`
