# clang 21 and older rejected every program

- **Found:** 2026-12-18, when the first release build ran the tests on Linux
- **Fixed in:** `d59c252` (2026-12-18 02:37)
- **Area:** LLVM IR (`src/codegen.rs`), driver (`src/driver.rs`)
- **Severity:** high (nothing could be built with those versions); present
  since async functions (`d2d1025`)

## Symptom
The tests in `tests/run` passed with clang 23 and failed on a machine with an
older one.

## Cause
Every program declares `llvm.coro.end`, async or not. LLVM 22 made it return
`void`; LLVM 18 to 21 return an `i1`, and LLVM 17 and earlier also take no
token. Only the newest form was written.

## Fix
The driver reads clang's version and writes the form it expects. Apple numbers
its clang differently, so if clang rejects that form, the others are tried.

## Test
The `clang` jobs in `.github/workflows/release.yml`, which run all the tests
with each version from 15 to 22.
