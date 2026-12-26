//! The command line: `build`, `run`, `check` and `new`, which is in `project`.

use crate::analysis::{type_checker, typed};
use crate::ast;
use crate::cli::project::{self, BuildType};
use crate::cst::parser;
use crate::diagnostics::{Diagnostic, SourceMap, Span};
use crate::llvm::clang::{link, BuildDir};
use crate::llvm::codegen;
use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

const USAGE: &str = "\
Usage:
  cobblr build <file> [-o <output>] [--emit-llvm]
  cobblr run <file> [-- <args>...]
  cobblr check <file>
  cobblr new <project_name> [-t <exe|bin|llvm>]
  cobblr new gitignore
  cobblr [file]          print the syntax tree
  cobblr --version

--emit-llvm writes LLVM IR instead of an executable, as does `type = \"llvm\"`
under [build] in a config.toml beside the file.";

/// Where a command is reported as failed. The message has already been printed
/// when there is nothing more to say.
enum Failure {
    Reported,
    Message(String),
}

impl From<String> for Failure {
    fn from(message: String) -> Self {
        Failure::Message(message)
    }
}

/// Run a command and return the exit code, or `None` if `args` is not one.
pub fn run(args: &[String]) -> Option<i32> {
    let (command, rest) = args.split_first()?;
    let result = match command.as_str() {
        "build" => Options::parse(rest, true).and_then(|o| build(&o).map(|_| 0)),
        "run" => Options::parse(rest, false).and_then(|o| build_and_run(&o)),
        "check" => Options::parse(rest, false).and_then(|o| {
            compile(&o.file)?;
            Ok(0)
        }),
        "new" => project::new(rest).map(|_| 0).map_err(Failure::from),
        "--help" | "-h" => {
            println!("{}", USAGE);
            Ok(0)
        }
        "--version" | "-V" => {
            println!("cobblr {}", env!("CARGO_PKG_VERSION"));
            Ok(0)
        }
        _ => return None,
    };
    Some(result.unwrap_or_else(|failure| {
        if let Failure::Message(message) = failure {
            eprintln!("{}: {}", crate::diagnostics::error_word(), message);
        }
        1
    }))
}

struct Options {
    file: String,
    output: Option<PathBuf>,
    emit_llvm: bool,
    /// What `run` gives the program, after `--`.
    program_args: Vec<String>,
}

impl Options {
    fn parse(args: &[String], is_build: bool) -> Result<Self, Failure> {
        let mut file = None;
        let mut output = None;
        let mut emit_llvm = false;
        let mut program_args = Vec::new();
        let mut args = args.iter();
        while let Some(arg) = args.next() {
            match arg.as_str() {
                "--" if !is_build => {
                    program_args.extend(args.by_ref().cloned());
                }
                "-o" if is_build => match args.next() {
                    Some(path) => output = Some(PathBuf::from(path)),
                    None => return Err(format!("-o needs a path\n\n{}", USAGE).into()),
                },
                "--emit-llvm" if is_build => emit_llvm = true,
                flag if flag.starts_with('-') => {
                    return Err(format!("unknown option `{}`\n\n{}", flag, USAGE).into())
                }
                path if file.is_none() => file = Some(path.to_string()),
                extra => {
                    return Err(format!("unexpected argument `{}`\n\n{}", extra, USAGE).into())
                }
            }
        }
        match file {
            Some(file) => Ok(Options {
                file,
                output,
                emit_llvm,
                program_args,
            }),
            None => Err(format!("no file given\n\n{}", USAGE).into()),
        }
    }

    /// Outputs are named after the source and go in the current directory.
    fn output_path(&self, extension: &str) -> PathBuf {
        match &self.output {
            Some(path) => path.clone(),
            None => {
                // Not `with_extension`, which would turn `a.b` into `a.exe`.
                let mut name = Path::new(&self.file)
                    .file_stem()
                    .unwrap_or_default()
                    .to_os_string();
                if !extension.is_empty() {
                    name.push(".");
                    name.push(extension);
                }
                PathBuf::from(name)
            }
        }
    }
}

/// Functions written in Cobblr that come with every program: see the file.
const PRELUDE: &str = include_str!("../std/prelude.cblr");

/// The standard library's modules, written in Cobblr: `std::io` and so on.
const STD: &[(&str, &str)] = &[
    ("io", include_str!("../std/io.cblr")),
    ("env", include_str!("../std/env.cblr")),
    ("math", include_str!("../std/math.cblr")),
    ("text", include_str!("../std/text.cblr")),
    ("time", include_str!("../std/time.cblr")),
    ("sync", include_str!("../std/sync.cblr")),
];

/// `pub mod std { pub mod io { ... } ... }`, from the files above.
fn std_module(sources: &mut SourceMap) -> ast::Decl {
    let public = |decl: ast::Decl| {
        let span = decl.span.clone();
        ast::Decl::new(ast::DeclKind::Pub(Box::new(decl)), span)
    };
    let modules = STD
        .iter()
        .map(|(name, text)| {
            let base = sources.add(&format!("<std::{}>", name), text);
            let decls = parse_at(text, base).expect("the standard library parses").decls;
            let name = ast::Ident::new(name.to_string(), base..base);
            public(ast::Decl::new(ast::DeclKind::Module(name, Some(decls)), base..base))
        })
        .collect();
    let name = ast::Ident::new("std".to_string(), 0..0);
    public(ast::Decl::new(ast::DeclKind::Module(name, Some(modules)), 0..0))
}

struct Compiled {
    sources: SourceMap,
    program: typed::Program,
}

/// Parse a file whose spans start at `base` among all the files'.
pub fn parse_at(source: &str, base: usize) -> Result<ast::Program, Vec<Diagnostic>> {
    parser::parse(source).into_ast(base)
}

fn compile(file: &str) -> Result<Compiled, Failure> {
    let source =
        fs::read_to_string(file).map_err(|e| format!("cannot read `{}`: {}", file, e))?;
    match check(file, &source) {
        Ok(compiled) => Ok(compiled),
        Err((sources, errors)) => {
            for error in &errors {
                error.emit(&sources);
                eprintln!();
            }
            let plural = if errors.len() == 1 { "" } else { "s" };
            eprintln!("{} error{} in {}", errors.len(), plural, file);
            Err(Failure::Reported)
        }
    }
}

/// Check the program in `file`, whose text is `source`, or find every error
/// in it. Its modules are read from beside it.
fn check(file: &str, source: &str) -> Result<Compiled, (SourceMap, Vec<Diagnostic>)> {
    let mut sources = SourceMap::default();
    let base = sources.add(file, source);
    let prelude_base = sources.add("<prelude>", PRELUDE);
    let mut loaded = Loaded::default();
    let mut ast = loaded.parse(source, base);
    let dir = Path::new(file).parent().unwrap_or(Path::new(""));
    load_modules(&mut ast.decls, dir, &mut sources, &mut loaded);

    // Syntax errors do not stop the checking, but a missing module would make
    // each of its names unknown, and where braces do not balance the parser
    // guessed where blocks end, so what is in which scope cannot be trusted.
    let mut type_errors = Vec::new();
    let trusted = !loaded.unbalanced || loaded.syntax.is_empty();
    if loaded.missing.is_empty() && trusted {
        // The prelude's declarations come first, and the standard library.
        let prelude = parse_at(PRELUDE, prelude_base).expect("the prelude parses");
        let user = std::mem::replace(&mut ast.decls, prelude.decls);
        ast.decls.push(std_module(&mut sources));
        ast.decls.extend(user);
        match type_checker::type_check(&ast, &loaded.quiet) {
            Ok(program) if loaded.syntax.is_empty() => return Ok(Compiled { sources, program }),
            Ok(_) => {}
            Err(errors) => type_errors = errors,
        }
    }
    // Syntax errors first: the others often follow from them.
    Err((sources, [loaded.syntax, loaded.missing, type_errors].concat()))
}

/// What is wrong with a program's files, found as they are parsed and loaded.
#[derive(Default)]
struct Loaded {
    syntax: Vec<Diagnostic>,
    missing: Vec<Diagnostic>,
    /// Where type errors may only follow from syntax errors.
    quiet: Vec<Span>,
    /// Whether some file has a `{` without its `}`, or the other way round.
    unbalanced: bool,
}

impl Loaded {
    /// Parse a file whose spans start at `base`, keeping its errors.
    fn parse(&mut self, source: &str, base: usize) -> ast::Program {
        let parse = parser::parse(source);
        self.unbalanced |= !parse.balanced;
        let lowered = parse.lower(base);
        self.syntax.extend(lowered.errors);
        self.quiet.extend(lowered.quiet);
        lowered.program
    }
}

/// Load the file of each module declared with `mod name;`, however deep,
/// putting its declarations in place. A module's own modules are in a
/// folder named after it: `dir` is that folder for these declarations.
/// `mod name;` loads name.cblr there, or else name/mod.cblr.
fn load_modules(decls: &mut [ast::Decl], dir: &Path, sources: &mut SourceMap, loaded: &mut Loaded) {
    for decl in decls.iter_mut() {
        let decl = match &mut decl.kind {
            ast::DeclKind::Pub(inner) => &mut **inner,
            _ => decl,
        };
        let ast::DeclKind::Module(name, body) = &mut decl.kind else {
            continue;
        };
        let folder = dir.join(&name.kind);
        if body.is_none() {
            let file = dir.join(format!("{}.cblr", name.kind));
            let nested = folder.join("mod.cblr");
            let Some(path) = [&file, &nested].into_iter().find(|p| p.is_file()) else {
                loaded.missing.push(
                    Diagnostic::error("E0251", format!("cannot find module `{}`", name.kind))
                        .primary(name.span.clone(), "no file for it")
                        .help(format!(
                            "create `{}` or `{}`",
                            file.display().to_string().replace('\\', "/"),
                            nested.display().to_string().replace('\\', "/")
                        )),
                );
                *body = Some(Vec::new());
                continue;
            };
            let text = match fs::read_to_string(path) {
                Ok(text) => text,
                Err(e) => {
                    loaded.missing.push(
                        Diagnostic::error("E0251", format!("cannot read `{}`: {}", path.display(), e))
                            .primary(name.span.clone(), "for this module"),
                    );
                    *body = Some(Vec::new());
                    continue;
                }
            };
            let base = sources.add(&path.display().to_string().replace('\\', "/"), &text);
            *body = Some(loaded.parse(&text, base).decls);
        }
        if let Some(decls) = body {
            load_modules(decls, &folder, sources, loaded);
        }
    }
}

fn build(options: &Options) -> Result<(), Failure> {
    let emit_llvm =
        options.emit_llvm || project::build_type(Path::new(&options.file))? == BuildType::Llvm;
    let compiled = compile(&options.file)?;
    let ir = codegen::emit(&compiled.program, &compiled.sources);
    if emit_llvm {
        let path = options.output_path("ll");
        return fs::write(&path, ir)
            .map_err(|e| format!("cannot write `{}`: {}", path.display(), e).into());
    }
    let dir = BuildDir::create()?;
    link(&dir, &ir, &options.output_path(env::consts::EXE_EXTENSION))?;
    Ok(())
}

fn build_and_run(options: &Options) -> Result<i32, Failure> {
    let compiled = compile(&options.file)?;
    let ir = codegen::emit(&compiled.program, &compiled.sources);
    let dir = BuildDir::create()?;
    let exe = dir
        .path
        .join("program")
        .with_extension(env::consts::EXE_EXTENSION);
    link(&dir, &ir, &exe)?;
    let status = Command::new(&exe)
        .args(&options.program_args)
        .status()
        .map_err(|e| format!("cannot run `{}`: {}", exe.display(), e))?;
    Ok(status.code().unwrap_or(1))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::cst::lexer::Lexer;

    fn programs() -> Vec<(String, String)> {
        let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests");
        let mut files = Vec::new();
        for folder in ["run", "check", "parse"] {
            for entry in fs::read_dir(root.join(folder)).unwrap() {
                let path = entry.unwrap().path();
                if path.extension().is_some_and(|e| e == "cblr") {
                    let source = fs::read_to_string(&path).unwrap();
                    files.push((path.display().to_string(), source));
                }
            }
        }
        files.sort();
        files
    }

    /// Delete, repeat and swap tokens, as editing a file does, and check what
    /// is left: nothing may panic, and a file with a syntax error must fail
    /// with at least that error.
    #[test]
    fn broken_programs_are_checked_without_a_panic() {
        let mut seed = 2463534242u64;
        let mut random = |below: usize| {
            seed ^= seed << 13;
            seed ^= seed >> 7;
            seed ^= seed << 17;
            (seed % below as u64) as usize
        };
        let rounds = env::var("COBBLR_FUZZ_ROUNDS").ok().and_then(|n| n.parse().ok()).unwrap_or(5);
        for (file, source) in programs() {
            let tokens: Vec<&str> = Lexer::new(&source).map(|t| &source[t.span]).collect();
            if tokens.is_empty() {
                continue;
            }
            for _ in 0..rounds {
                let mut tokens = tokens.clone();
                let (a, b) = (random(tokens.len()), random(tokens.len()));
                match random(3) {
                    0 => drop(tokens.remove(a)),
                    1 => tokens.insert(a, tokens[b]),
                    _ => tokens.swap(a, b),
                }
                let broken = tokens.concat();
                let result = std::panic::catch_unwind(|| check(&file, &broken).map(|_| ()));
                match result {
                    Err(_) => panic!("checking this panicked:\n{}", broken),
                    Ok(Ok(())) => assert!(
                        parser::parse(&broken).errors.is_empty(),
                        "a file with syntax errors was accepted:\n{}",
                        broken
                    ),
                    Ok(Err((_, errors))) => assert!(!errors.is_empty(), "failed without an error:\n{}", broken),
                }
            }
        }
    }
}
