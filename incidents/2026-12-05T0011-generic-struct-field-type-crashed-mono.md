# Reading a field of a generic struct crashed the compiler

- **Found:** 2026-12-05, while adding traits (Phase 3d)
- **Fixed in:** `44726ca` (2026-12-05 00:11)
- **Area:** type checker (`field_of`), surfacing in `src/mono.rs`
- **Severity:** high (compiler panic)

## Symptom
```
let q = bumped(Pair <- (left: 1, right: 2));
println("{} {}", q.left, q.right);
```
panicked: `index out of bounds: the len is 0 but the index is 0` in
`Type::substitute`, called from monomorphization.

## Cause
`q.left` was typed with the field's declared type, `T`, instead of `int`
for `Pair<int>`. The type parameter then leaked into `main`, which has no
type arguments to replace it with. The same class of bug as the empty
generic struct printing, in another place; earlier tests only read generic
fields inside their own `impl`, where `T` is in scope.

## Fix
Use the field types for the struct's type arguments (`Types::fields`).
Searched the other uses of declared field types: the rest are correct.

## Test
`tests/run/traits.cblr`
