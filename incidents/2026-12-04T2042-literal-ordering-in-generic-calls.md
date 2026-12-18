# `first_some(None, Some(3))` could not infer `T`

- **Found:** 2026-12-04, while adding generics (Phase 3c)
- **Fixed in:** `76aac3d` (2026-12-04 20:42)
- **Area:** type checker, `solve_args`
- **Severity:** medium (valid code rejected)

## Symptom
``error[E0226]: cannot tell which `Option` `None` is`` on the first
argument, though `Some(3)` says `T` is `int`.

## Cause
Both arguments counted as literal-like, so they were checked in order, and
`None` came before anything had solved `T`.

## Fix
Three rounds: values that show their own types, then literals, then values
whose type only comes from context (`None`, `Ok(..)`, `Err(..)`).

## Test
`tests/run/generics.cblr`
