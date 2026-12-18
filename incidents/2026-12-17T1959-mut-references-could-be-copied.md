# A `&mut` reference could be copied, so memory could be used after it was freed

- **Found:** 2026-12-05, while planning lifetimes (Phase 4d)
- **Fixed in:** `c39f34a` (2026-12-17 19:59)
- **Area:** type rules (`src/typed.rs`) and type checker
- **Severity:** high (a program the compiler accepted read freed memory);
  present since Phase 3a, exploitable since `Vec` in Phase 4b

## Symptom
This compiled, and printed what happened to be left in freed memory:

```
let mut v = [1, 2, 3];
let r1 = &mut v;
let r2 = r1;
let first = &r1[0];
for i in 0..100 { r2.push(i); }
println("{}", *first);
```

## Cause
Every reference counted as `Copy`, `&mut` included, so `r1` and `r2`
were two ways to change `v`. The borrow checker follows loans by the
variable they are made through: `first` borrowed through `r1`, and
nothing connected that to changes made through `r2`. Growing `v` moved
its items to new memory, and `first` still pointed at the old.

## Fix
As in Rust, a `&mut` is moved rather than copied, so after `let r2 = r1;`
`r1` cannot be used. Passing a `&mut` variable to a `&mut` parameter,
or calling a method on it, lends it for the call (`&mut *r`), so it can
still be used afterwards, and existing programs are unaffected.

## Test
`tests/check/mut_moves.cblr`, `tests/run/borrowing.cblr` (`add_twice`)
