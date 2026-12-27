# Using a type that contains itself overflowed the compiler's stack

- **Found:** by the fuzz test in `src/cli/driver.rs`
- **Fixed in:** `9ddaef2` (2026-12-26)
- **Area:** type checker, borrow checker
- **Severity:** high (allowed types such as `enum Tree { Node(Vec<Tree>), Leaf }`
  crashed the compiler)

## Symptom
Printing or comparing a value of such a type, passing it to a function or
returning it stopped the compiler with "has overflowed its stack". So did
using a type that contains itself directly, instead of only reporting E0221.

## Cause
`contains_fn` and `Types::may_borrow` called themselves on each type inside a
type, without noticing one they were already looking into: `Tree` led to
`Vec<Tree>`, which led to `Tree` again.

## Fix
Both now use `Types::any_part`, which looks into each type only once. Types
whose arguments grow are never the same twice, so they are not covered: see
`PLANNED_CHANGES.md`.

## Test
`tests/run/recursive_types.cblr`, `tests/check/recursive_types.cblr`
