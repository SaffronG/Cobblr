# Borrowing through a reference in a field forgot what it pointed to

- **Found:** 2026-12-17, while adding per-field borrows (Phase 4e)
- **Fixed in:** `1275b28` (2026-12-17 20:22)
- **Area:** borrow checker (`src/borrows.rs`)
- **Severity:** high (a program the compiler accepted read freed memory);
  present since Phase 4d, when references could be stored in fields

## Symptom
Both compiled. The first printed 5 though `q` was a `&` borrow of `a`;
the second read an item of `v` after growing `v` had freed it:

```
let p = Pair <- (first: &a, second: &b);
let q = &*p.first;
a = 5;
println("{}", *q);
```

```
let h = (&v, 1);
let item = &h.0[0];
v.push(4);
println("{}", *item);
```

## Cause
Borrowing through a reference must also keep what that reference borrows
borrowed. The borrow checker did so only when the reference was the
variable itself (`*r`, a path starting with a dereference), not when it
was a field or tuple item (`*p.first`, whose path starts with the field).
The return check and the check on storing through a parameter had the same
test.

## Fix
All three look for a dereference anywhere in the path.

## Test
`tests/check/borrow_flows.cblr` (`through_a_field`, `through_a_tuple`)
