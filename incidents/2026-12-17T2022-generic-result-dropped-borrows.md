# A generic method's result did not keep its argument borrowed

- **Found:** 2026-12-17, while testing borrow flows (Phase 4e)
- **Fixed in:** `1275b28` (2026-12-17 20:22)
- **Area:** elision rules (`Types::returned_borrows` in `src/typed.rs`)
- **Severity:** high (a program the compiler accepted read freed memory);
  found in the Phase 4d code

## Symptom
This compiled, and `v` was a view of text that `push_str` may have
moved:

```
struct Box { n: int }
impl Box {
    fn keep<T>(&self, x: T) -> T { x }
}
fn main() {
    let b = Box <- (n: 1);
    let mut s = "abc".to_string();
    let v = b.keep(&s);
    s.push_str("defghijklmnopqrstuvwxyz0123456789");
    println("{}", v);
}
```

## Cause
By the elision rules, a `&self` method's result borrows only from
`self`. That is right for references written in the signature, but a type
parameter carries borrows of its own: with `T = BStr`, the result is `x`,
a view of `s`. The call's result held no loan on `s`.

## Fix
As in Rust, a type parameter in the result may hold the borrows of every
parameter whose type mentions it, so `keep`'s result holds `x`'s.
Parameters of a type parameter's type now get outside loans in the
function's own body too, so returning them is checked the same way.

## Test
`tests/check/borrow_flows.cblr` (`generic_result`),
`tests/run/borrow_flows.cblr` (`h.pass(&second)`)
