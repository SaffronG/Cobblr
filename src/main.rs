pub mod analysis;
pub mod ast;
pub mod cli;
pub mod cst;
pub mod diagnostics;
pub mod llvm;

use cli::driver;
use std::env;
use std::fs;
use std::process;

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

    match driver::parse_at(&source, 0) {
        Ok(program) => {
            println!("{:#?}", program);
        }
        Err(errors) => {
            let sources = diagnostics::SourceMap::single(file_name, &source);
            for error in &errors {
                error.emit(&sources);
                eprintln!();
            }
            process::exit(1);
        }
    }
}
