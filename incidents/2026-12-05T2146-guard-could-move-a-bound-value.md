# A `match` guard that moved a value would have freed it twice

- **Found:** 2026-12-05, while adding drops (Phase 4a)
- **Fixed in:** `a6e8929` (2026-12-05 21:46)
- **Area:** move checker (`src/moves.rs`)
- **Severity:** high, caught before release

## Symptom
`Some(s) if take(s) => ...` was accepted. With drops, `take` frees `s`, and
then the arm, which owns `s` once its guard passes, would free it again.
If the guard failed, the next arm would see the value already gone.

## Cause
Guards were checked like any expression, so moving in one was allowed. It
was harmless before, when nothing owned memory.

## Fix
`` a guard cannot move `s` `` (E0240), as in Rust: a guard only decides
whether its arm runs.

## Test
`tests/check/string_moves.cblr`
