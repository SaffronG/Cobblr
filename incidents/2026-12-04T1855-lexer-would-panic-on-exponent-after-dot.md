# Lexer would panic on `t.1e5`

- **Found:** 2026-12-04, while adding exponent float literals
- **Fixed in:** `24be4cf` (2026-12-04 18:55), before it shipped
- **Area:** lexer (`src/lexer.rs`)
- **Severity:** high (compiler crash), caught before release

## Symptom
Would have been a panic (slice out of range) when a float literal with an
exponent follows a `.`, as in `t.1e5`.

## Cause
After a `.`, a float token is split into two tuple indexes (`t.0.1`). The
split assumed the token contains a `.`; `1e5` does not, so the computed
range ran past the token's end.

## Fix
Only split float tokens without an exponent after a `.`; others are left
for the parser to report.
