# `1E3` printed as `1e+03`

- **Found:** 2026-12-04, while adding `f64` floats
- **Fixed in:** `24be4cf` (2026-12-04 18:55)
- **Area:** runtime (`runtime/cobblr_rt.c`, `cobblr_print_float`)
- **Severity:** low (wrong output format)

## Symptom
`println("{}", 1E3)` printed `1e+03` instead of `1000`.

## Cause
The shortest round-trip digits were printed with `%g`, which switches to
exponent form once the exponent reaches the precision. With one significant
digit, anything from 10 up was printed in exponent form.

## Fix
Plain decimals unless the exponent is below -5 or 17 and above; exponent
form otherwise (`6.02e+23`).

## Test
`tests/run/floats.cblr`
