//! The middle of the compiler: makes a typed program from the AST, or finds
//! what is wrong with it. `type_checker` runs the others, in this order: types
//! and `captures`, then `moves`, `borrows`, and `mono` for generics.

pub mod borrows;
pub mod captures;
pub mod mono;
pub mod moves;
pub mod type_checker;
pub mod typed;
