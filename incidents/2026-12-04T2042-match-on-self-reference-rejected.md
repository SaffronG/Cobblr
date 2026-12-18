# `match self` failed when `self` is `&self`

- **Found:** 2026-12-04, while adding methods (Phase 3b)
- **Fixed in:** `76aac3d` (2026-12-04 20:42)
- **Area:** type checker, `check_match`
- **Severity:** medium (valid code rejected)

## Symptom
```
fn is_go(&self) -> bool { match self { Light::Green => true, _ => false } }
```
reported ``expected `&Light`, found `Light` `` on the pattern.

## Cause
Patterns were checked against the scrutinee's type as it was, a reference.

## Fix
Look through references in the scrutinee, as `.` and `==` do. Binding a
non-`Copy` part through a reference is still reported as a move out of a
reference (E0231); Rust would bind by reference there (known gap).

## Test
`tests/run/methods.cblr`
