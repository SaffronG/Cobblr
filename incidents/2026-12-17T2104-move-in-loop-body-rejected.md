# Moving a variable declared inside a loop was reported as a second move

- **Found:** 2026-12-17, while testing closures made in a loop (Phase 5b)
- **Fixed in:** `02782e9` (2026-12-17 21:04)
- **Area:** move checker (`src/moves.rs`)
- **Severity:** high (common, valid programs were rejected); present since
  Phase 2, when the move checker began following loops (`525d12b`)

## Symptom
```
for i in 0..3 {
    let s = "a".to_string();
    consume(s);
}
```
was rejected: "`s` was moved ... moved here, the time before around the
loop". So was `for t in v { consume(t); }`.

## Cause
The move checker goes round a loop until what has been moved stops
changing. A move of `s` in one time round was still recorded the next,
though `let` makes a new `s` each time; nothing cleared it.

## Fix
Declaring a variable (`let`, a `let` pattern, a `for` loop's variable
each time round, a `match` arm's names) clears what was moved out of it.

## Test
`tests/run/loop_moves.cblr`, `tests/run/closure_values.cblr`
