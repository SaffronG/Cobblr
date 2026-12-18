pub mod ast;
pub mod borrows;
pub mod captures;
pub mod codegen;
pub mod diagnostics;
pub mod driver;
pub mod layout;
pub mod lexer;
pub mod mono;
pub mod moves;
pub mod tokens;
pub mod type_checker;
pub mod typed;

#[macro_use]
extern crate lalrpop_util;

use std::env;
use std::fs;
use std::process;

lalrpop_mod!(cobblr);

fn main() {
    let args: Vec<String> = env::args().collect();

    if let Some(code) = driver::run(&args[1..]) {
        process::exit(code);
    }

    let (file_name, source) = if args.len() > 1 {
        let path = &args[1];
        match fs::read_to_string(path) {
            Ok(s) => (path.as_str(), s),
            Err(e) => {
                eprintln!("Failed to read file '{}': {}", path, e);
                process::exit(1);
            }
        }
    } else {
        println!("Enter Cobblr code, then press Ctrl+D:");
        let mut buf = String::new();
        if let Err(e) = std::io::stdin().read_line(&mut buf) {
            eprintln!("Failed to read stdin: {}", e);
            process::exit(1);
        }
        ("<stdin>", buf)
    };

    println!("--- Lexing & Parsing ---");

    match driver::parse(&source) {
        Ok(program) => {
            println!("{:#?}", program);
        }
        Err(err) => {
            err.emit(&diagnostics::SourceMap::single(file_name, &source));
            process::exit(1);
        }
    }
}
