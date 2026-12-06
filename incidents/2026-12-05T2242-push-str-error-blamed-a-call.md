# The error for `s.push_str(&s)` blamed a call

- **Found:** 2026-12-05, while adding `for` loops over a `Vec` (Phase 4b)
- **Fixed in:** `0c314ef` (2026-12-05 22:42)
- **Area:** borrow checker (`src/borrows.rs`)
- **Severity:** low (right error, wrong note); since `a6e8929`

## Symptom
`s.push_str(&s)` was rightly rejected, with the note "the borrow lasts
until the call it is passed to returns", though there is no call: the
text added is still being read while `s` grows.

## Cause
A loan that no variable holds, but something keeps live, was always
described as a call's argument. `push_str` reused that mechanism, as do
`for` loops in Phase 4b, which would have had the same wrong note.

## Fix
Each loan kept live this way records what keeps it: a call, a loop, text
being added, or a block's value. The note says which.

## Test
`tests/check/string_borrows.cblr`, `tests/check/vec_borrows.cblr`
