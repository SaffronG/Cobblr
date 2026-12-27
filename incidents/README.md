# Incidents

Bugs found while building the compiler, one file each, so that what went
wrong and why is not lost. Files are named by the time of the commit that
fixed them (`YYYY-MM-DDTHHMM`, local time, -07:00), then a short summary.

Each records where it was found, the symptom, the cause, the fix, and the
test that now covers it. "Caught before release" means it was found while
writing the code, before any commit had it.

| When | Incident | Severity |
|---|---|---|
| 2026-12-04 18:55 | [`1E3` printed as `1e+03`](2026-12-04T1855-float-exponent-printed-in-scientific-form.md) | low |
| 2026-12-04 18:55 | [Lexer would panic on `t.1e5`](2026-12-04T1855-lexer-would-panic-on-exponent-after-dot.md) | high, caught before release |
| 2026-12-04 19:20 | [`f32` overflow message printed 300 digits](2026-12-04T1920-f32-overflow-message-printed-300-digits.md) | low |
| 2026-12-04 19:20 | [`f32` would print its double's digits](2026-12-04T1920-f32-would-print-its-double-digits.md) | medium, caught before release |
| 2026-12-04 20:04 | [Duplicate-type note and doubled comparison errors](2026-12-04T2004-duplicate-type-message-and-double-comparison-errors.md) | low |
| 2026-12-04 20:42 | [`match self` failed on `&self`](2026-12-04T2042-match-on-self-reference-rejected.md) | medium |
| 2026-12-04 20:42 | [Generic struct fields printed empty](2026-12-04T2042-generic-struct-fields-printed-empty.md) | high |
| 2026-12-04 20:42 | [`first_some(None, Some(3))` could not infer `T`](2026-12-04T2042-literal-ordering-in-generic-calls.md) | medium |
| 2026-12-04 20:42 | [Generic code: missing, cascading and misleading errors](2026-12-04T2042-generic-diagnostic-gaps.md) | medium |
| 2026-12-05 00:11 | [Generic struct field crashed monomorphization](2026-12-05T0011-generic-struct-field-type-crashed-mono.md) | high |
| 2026-12-05 00:11 | [`impl Trait for (int, bool)` did not parse](2026-12-05T0011-impl-trait-for-tuple-did-not-parse.md) | medium |
| 2026-12-05 21:46 | [The borrow checker never finished on some loops](2026-12-05T2146-borrow-checker-hung-on-loops.md) | high |
| 2026-12-05 21:46 | [The same borrow error pointed at different lines on each run](2026-12-05T2146-borrow-error-varied-between-runs.md) | low |
| 2026-12-05 21:46 | [`s.push_str(&s)` would have read freed memory](2026-12-05T2146-push-str-of-itself-read-freed-memory.md) | high, caught before release |
| 2026-12-05 21:46 | [A `match` guard could move a value and free it twice](2026-12-05T2146-guard-could-move-a-bound-value.md) | high, caught before release |
| 2026-12-05 22:42 | [A method call on a slice was rejected as an index](2026-12-05T2242-method-on-a-slice-was-rejected.md) | medium, caught before release |
| 2026-12-05 22:42 | [The error for `s.push_str(&s)` blamed a call](2026-12-05T2242-push-str-error-blamed-a-call.md) | low |
| 2026-12-05 23:30 | [A global with an error made the globals using it report errors too](2026-12-05T2330-global-errors-cascaded.md) | low, caught before release |
| 2026-12-17 19:59 | [A `&mut` reference could be copied, so memory could be used after it was freed](2026-12-17T1959-mut-references-could-be-copied.md) | high |
| 2026-12-17 20:22 | [A generic method's result did not keep its argument borrowed](2026-12-17T2022-generic-result-dropped-borrows.md) | high |
| 2026-12-17 20:22 | [Borrowing through a reference in a field forgot what it pointed to](2026-12-17T2022-borrow-through-field-reference-lost.md) | high |
| 2026-12-17 20:22 | [Borrowing a returned reference forgot what it borrowed](2026-12-17T2022-borrow-of-temporary-lost-its-loans.md) | high |
| 2026-12-17 20:22 | [A `&mut` variable could not be passed to a generic `&mut Vec<T>`](2026-12-17T2022-generic-vec-parameter-not-inferred.md) | medium |
| 2026-12-17 20:22 | [Borrow errors called a borrowed item `value`](2026-12-17T2022-borrowed-item-named-value.md) | low |
| 2026-12-17 21:04 | [Moving a variable declared inside a loop was reported as a second move](2026-12-17T2104-move-in-loop-body-rejected.md) | high |
| 2026-12-18 02:37 | [clang 21 and older rejected every program](2026-12-18T0237-older-clang-rejected-every-program.md) | high |
| 2026-12-22 16:45 | [A pattern such as `Circle(_)` made the checker panic](2026-12-22T1645-unknown-lone-variant-pattern-panicked.md) | high |
| 2026-12-22 16:45 | [Checking a `match` crashed when its value's type held an error](2026-12-22T1645-coverage-crashed-on-error-inside-type.md) | high |
| 2026-12-26 18:26 | [Using a type that contains itself overflowed the stack](2026-12-26T1826-recursive-types-overflowed-the-stack.md) | high |
