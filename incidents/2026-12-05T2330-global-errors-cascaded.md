# A global with an error made the globals using it report errors too

- **Found:** 2026-12-05, while adding global variables (Phase 4c)
- **Fixed in:** `01392cc` (2026-12-05 23:30)
- **Area:** type checker (globals)
- **Severity:** low, caught before release

## Symptom
`let WRONG: bool = 5;` was rightly reported, and then
`let USES_WRONG = WRONG;` also got "a global's value must be a
constant", although it is one.

## Cause
After the error, `WRONG` read as an error value, which the constant
folder did not recognise as one already reported.

## Fix
Folding an error value says nothing more.

## Test
`tests/check/globals.cblr`
