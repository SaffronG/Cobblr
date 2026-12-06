# A method call on a slice was rejected as an index

- **Found:** 2026-12-05, while testing slices (Phase 4b)
- **Fixed in:** `0c314ef` (2026-12-05 22:42)
- **Area:** type checker
- **Severity:** medium, caught before release

## Symptom
`owned[0..3].len()` gave two wrong errors: "ranges are not supported yet"
and "text cannot be indexed by position", although `owned[0..3]` alone
worked.

## Cause
`v[i]` was made a place, so that `v[i] = x` and `&v[i]` work. A method
call borrows a place where it is, so it checked `owned[0..3]` as one,
taking the range for an index.

## Fix
`s[a..b]` is never a place: it is a new `BStr`.

## Test
`tests/run/chars.cblr`
