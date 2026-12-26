# A pattern such as `Circle(_)` made the checker panic

- **Found:** 2026-12-22, by the new fuzz test of the whole checker, while
  making files with syntax errors be checked
- **Fixed in:** not committed yet (2026-12-22)
- **Area:** type checker (patterns)
- **Severity:** high (any program with such a pattern crashed the compiler);
  present since enums were compiled (`525d12b`)

## Symptom
`match s { Circle(_) => 1, _ => 2 }`, with the enum's name left out, stopped
the compiler with "entered unreachable code: a lone name is a binding".

## Cause
A lone name in a pattern is a binding, unless it has parentheses: then it was
taken to be `Some`, `Ok` or `Err`, and anything else was thought impossible.
The parser accepts any name there.

## Fix
Any other name is reported as an unknown variant, with help to write it with
its enum.

## Test
`tests/check/unknown_variant_pattern.cblr`
