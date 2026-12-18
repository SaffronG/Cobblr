# A `&mut` variable could not be passed to a generic `&mut Vec<T>`

- **Found:** 2026-12-17, while testing borrow flows (Phase 4e)
- **Fixed in:** `1275b28` (2026-12-17 20:22)
- **Area:** type checker (`Solver` in `src/type_checker.rs`)
- **Severity:** medium (valid programs were rejected); present since Phase 4b

## Symptom
```
fn put<T>(v: &mut Vec<T>, x: T) { v.push(x) }
fn main() {
    let mut keep: Vec<int> = [];
    let r = &mut keep;
    put(r, 1);
}
```
was rejected: "expected `&mut Vec<T>`, found `&mut Vec<i64>`".
`put(&mut keep, 1)` happened to work, as `T` was solved from the other
argument first.

## Cause
`Solver::unify`, which works out type arguments, matched tuples, structs,
enums and references, but not `Vec` or slices, so `T` inside
`&mut Vec<T>` was never solved from an argument and the types were
compared as they stood.

## Fix
`unify` and `mentions_params` look inside `Vec` and slice types.

## Test
`tests/run/borrow_flows.cblr` (`keep(r, "lit")`)
