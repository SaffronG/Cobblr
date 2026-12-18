# `s.push_str(&s)` would have read freed memory

- **Found:** 2026-12-05, while testing strings (Phase 4a)
- **Fixed in:** `a6e8929` (2026-12-05 21:46)
- **Area:** type checker and borrow checker
- **Severity:** high, caught before release

## Symptom
`s.push_str(&s)` was accepted. At run time, growing `s` to make room moves
its text to new memory and frees the old, which is where the text to copy
was read from.

## Cause
Two gaps. The argument was checked as any value and then looked through,
so `&s` became a plain reference to `s`, which carries no loan once looked
through. And the borrow checker only held the argument's loans while
checking the argument, not while `s` was changed.

## Fix
The argument is checked as a `BStr`, so `&s` is a view with a loan on `s`,
and that loan is held while `s` is changed: `cannot change `s` while it is
borrowed`, as in Rust.

## Test
`tests/check/string_borrows.cblr` (`appended_to_itself`)
