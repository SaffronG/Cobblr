# Checking a `match` crashed when its value's type held an error

- **Found:** 2026-12-22, by the new fuzz test of the whole checker, while
  making files with syntax errors be checked
- **Fixed in:** not committed yet (2026-12-22)
- **Area:** type checker (match coverage)
- **Severity:** high (a typo inside a matched tuple crashed the compiler);
  present since enums were compiled (`525d12b`)

## Symptom
`let pair = (1, nope(1.0));` followed by a `match pair` with enum patterns
stopped the compiler with "index out of bounds", instead of reporting that
`nope` does not exist.

## Cause
Coverage was skipped when the value's type was an error, but not when an
error was only part of it. The check then had no constructors for that part.

## Fix
Coverage is skipped when an error is anywhere in the type: the error itself
was reported.

## Test
`tests/check/match_on_error_inside.cblr`
