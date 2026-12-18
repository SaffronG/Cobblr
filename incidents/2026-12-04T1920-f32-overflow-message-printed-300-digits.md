# Out-of-range `f32` literal printed as 300 digits in its error

- **Found:** 2026-12-04, while adding `f32` (committed with Phase 1)
- **Fixed in:** `36d4e5a` (2026-12-04 19:20)
- **Area:** type checker, E0213
- **Severity:** low (unreadable diagnostic)

## Symptom
`let d: f32 = 1e300;` reported
``error[E0213]: `1000000000…000` does not fit in `f32` ``, with every digit.

## Cause
The literal's `f64` value was formatted with `{}`, which prints the full
decimal expansion.

## Fix
Format it with `{:e}`: `` `1e300` does not fit in `f32` ``.

## Test
`tests/check/f32.cblr`
