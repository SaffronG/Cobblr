# Borrowing a returned reference forgot what it borrowed

- **Found:** 2026-12-17, while adding `&mut` slices (Phase 4e)
- **Fixed in:** `1275b28` (2026-12-17 20:22)
- **Area:** borrow checker (`src/borrows.rs`)
- **Severity:** high (a program the compiler accepted read freed memory);
  present since Phase 4d, when functions could return references

## Symptom
This compiled, and read an item of `v` after growing `v` had freed it:

```
fn first_of(v: &Vec<int>) -> &int { &v[0] }
fn main() {
    let mut v = [1, 2, 3];
    let r = &first_of(&v);
    for i in 0..100 { v.push(i); }
    println("{}", **r);
}
```

## Cause
`&e` where `e` is not a place borrows a temporary holding `e`'s value.
The borrow checker made a loan on the temporary, but dropped the loans the
value itself held: `first_of`'s result borrows `v`, and so `r` should
too.

## Fix
A borrow of a temporary also holds what the temporary's value held.

## Test
`tests/check/borrow_flows.cblr` (`borrow_of_returned_reference`)
