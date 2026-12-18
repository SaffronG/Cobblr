# The same borrow error could point at different lines on each run

- **Found:** 2026-12-05, while adding strings (Phase 4a)
- **Fixed in:** `a6e8929` (2026-12-05 21:46)
- **Area:** borrow checker (`src/borrows.rs`)
- **Severity:** low (the error was right, but its "used later here" label
  moved, and snapshot tests failed at random); present since Phase 3a

## Symptom
`tests/check/loop_borrows.cblr` passed and failed in turn without changes:
"and the borrow is used later here" pointed at `*last` on one run and at
`last = now` on another.

## Cause
When several variables hold the same loan, the conflict reported was the
first found while going through a `HashMap` of them, whose order changes
from run to run. No earlier test had two holders of one loan.

## Fix
The live loans are sorted by where they are next used, so the earliest use
is reported, every time.

## Test
`tests/check/loop_borrows.cblr` and `tests/check/string_borrows.cblr`, run
repeatedly.
