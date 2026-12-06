# The borrow checker never finished on some loops

- **Found:** 2026-12-05, while adding strings (Phase 4a)
- **Fixed in:** `a6e8929` (2026-12-05 21:46)
- **Area:** borrow checker (`src/borrows.rs`)
- **Severity:** high (`cobblr check` and `build` hung forever); present since
  Phase 3a

## Symptom
This never finished compiling:

```
let a = 1;
let mut last = &a;
for i in 0..3 {
    let now = &i;
    println("{}", *last);
    last = now;
}
```

## Cause
A loop is checked again and again until the loans its variables may hold
stop changing. Each pass made new loans for the same `&` expressions, with
new ids, so a variable that carried a loan into the next pass (`last`) held
a set that grew every time and never matched the one before.

Once that was fixed, a second problem showed: the program was accepted.
`&i` points to a slot that every iteration reuses, so `*last` would print
the current `i` rather than the previous one. Rust rejects it, as `i` does
not outlive its iteration.

## Fix
The same borrow met again around a loop is the same loan. A `for` loop's
variable is dropped at the end of each iteration, so a borrow of it that is
used later is an error: `` `i` does not live long enough ``. The end of a
block now does this for every variable declared in it.

## Test
`tests/check/loop_borrows.cblr`, which also has a loop that carries a valid
borrow around.
