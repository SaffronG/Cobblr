//! The `build`, `run` and `check` commands.

use crate::ast;
use crate::diagnostics::{self, Diagnostic, SourceMap};
use crate::lexer::Lexer;
use crate::{cobblr, codegen, type_checker, typed};
use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{self, Command};

const RUNTIME: &str = include_str!("../runtime/cobblr_rt.c");

const USAGE: &str = "\
Usage:
  cobblr build <file> [-o <output>] [--emit-llvm]
  cobblr run <file> [-- <args>...]
  cobblr check <file>
  cobblr [file]          print the syntax tree

--emit-llvm writes LLVM IR instead of an executable.";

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
        "--help" | "-h" => {
            println!("{}", USAGE);
            Ok(0)
        }
        _ => return None,
    };
    Some(result.unwrap_or_else(|failure| {
        if let Failure::Message(message) = failure {
            eprintln!("error: {}", message);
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
const PRELUDE: &str = include_str!("prelude.cblr");

/// The standard library's modules, written in Cobblr: `std::io` and so on.
const STD: &[(&str, &str)] = &[
    ("io", include_str!("std/io.cblr")),
    ("env", include_str!("std/env.cblr")),
    ("math", include_str!("std/math.cblr")),
    ("text", include_str!("std/text.cblr")),
    ("time", include_str!("std/time.cblr")),
    ("sync", include_str!("std/sync.cblr")),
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

/// A checked program and the files it came from.
struct Compiled {
    sources: SourceMap,
    program: typed::Program,
}

pub fn parse(source: &str) -> Result<ast::Program, Diagnostic> {
    parse_at(source, 0)
}

/// Parse a file whose spans start at `base` among all the files'.
pub fn parse_at(source: &str, base: usize) -> Result<ast::Program, Diagnostic> {
    let tokens = Lexer::new(source).map(move |token| match token {
        Ok((start, token, end)) => Ok((start + base, token, end + base)),
        Err(mut error) => {
            error.span = error.span.start + base..error.span.end + base;
            Err(error)
        }
    });
    cobblr::ProgramParser::new()
        .parse(tokens)
        .map_err(|e| diagnostics::from_parse_error(e, source, base))
}

fn compile(file: &str) -> Result<Compiled, Failure> {
    let source =
        fs::read_to_string(file).map_err(|e| format!("cannot read `{}`: {}", file, e))?;

    let mut sources = SourceMap::default();
    let base = sources.add(file, &source);
    let prelude_base = sources.add("<prelude>", PRELUDE);
    let checked = parse_at(&source, base)
        .map_err(|e| vec![e])
        .and_then(|mut ast| {
            let mut errors = Vec::new();
            let dir = Path::new(file).parent().unwrap_or(Path::new(""));
            load_modules(&mut ast.decls, dir, &mut sources, &mut errors);
            if !errors.is_empty() {
                return Err(errors);
            }
            // The prelude's declarations come first, and the standard library.
            let prelude = parse_at(PRELUDE, prelude_base).expect("the prelude parses");
            let user = std::mem::replace(&mut ast.decls, prelude.decls);
            ast.decls.push(std_module(&mut sources));
            ast.decls.extend(user);
            type_checker::type_check(&ast)
        });
    match checked {
        Ok(program) => Ok(Compiled { sources, program }),
        Err(errors) => {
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

/// Load the file of each module declared with `mod name;`, however deep,
/// putting its declarations in place. A module's own modules are in a
/// folder named after it: `dir` is that folder for these declarations.
/// `mod name;` loads name.cblr there, or else name/mod.cblr.
fn load_modules(decls: &mut [ast::Decl], dir: &Path, sources: &mut SourceMap, errors: &mut Vec<Diagnostic>) {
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
                errors.push(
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
                    errors.push(
                        Diagnostic::error("E0251", format!("cannot read `{}`: {}", path.display(), e))
                            .primary(name.span.clone(), "for this module"),
                    );
                    *body = Some(Vec::new());
                    continue;
                }
            };
            let base = sources.add(&path.display().to_string().replace('\\', "/"), &text);
            *body = Some(match parse_at(&text, base) {
                Ok(module) => module.decls,
                Err(error) => {
                    errors.push(error);
                    Vec::new()
                }
            });
        }
        if let Some(decls) = body {
            load_modules(decls, &folder, sources, errors);
        }
    }
}

fn build(options: &Options) -> Result<(), Failure> {
    let compiled = compile(&options.file)?;
    let ir = codegen::emit(&compiled.program, &compiled.sources);
    if options.emit_llvm {
        let path = options.output_path("ll");
        return fs::write(&path, ir)
            .map_err(|e| format!("cannot write `{}`: {}", path.display(), e).into());
    }
    let dir = BuildDir::create()?;
    link(&dir, &ir, &options.output_path(env::consts::EXE_EXTENSION))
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

/// Compile the IR and the runtime into an executable.
fn link(dir: &BuildDir, ir: &str, output: &Path) -> Result<(), Failure> {
    let ir_path = dir.write("program.ll", ir)?;
    let runtime_path = dir.write("cobblr_rt.c", RUNTIME)?;

    let clang = find_clang()?;
    let result = Command::new(&clang)
        // The IR names no target, so clang uses the host's and would warn.
        .args(["-O2", "-Wno-override-module"])
        // The runtime runs blocking reads and writes on threads.
        .args(if cfg!(windows) { &[][..] } else { &["-pthread"][..] })
        .args([&ir_path, &runtime_path])
        // std::math is in a library of its own on Linux. It goes after its users.
        .args(if cfg!(windows) { &[][..] } else { &["-lm"][..] })
        .arg("-o")
        .arg(output)
        .output()
        .map_err(|e| format!("cannot run `{}`: {}", clang.display(), e))?;
    if result.status.success() {
        return Ok(());
    }
    Err(format!(
        "clang failed ({})\n{}",
        result.status,
        String::from_utf8_lossy(&result.stderr)
    )
    .into())
}

/// $COBBLR_CLANG if set, otherwise the PATH, then LLVM's usual location.
fn find_clang() -> Result<PathBuf, Failure> {
    if let Some(path) = env::var_os("COBBLR_CLANG") {
        let path = PathBuf::from(path);
        if works(&path) {
            return Ok(path);
        }
        return Err(format!("COBBLR_CLANG is set to `{}`, which does not run", path.display()).into());
    }

    let mut candidates = vec![PathBuf::from("clang")];
    if cfg!(windows) {
        if let Some(dir) = env::var_os("ProgramFiles") {
            candidates.push(Path::new(&dir).join("LLVM").join("bin").join("clang.exe"));
        }
    }
    candidates.into_iter().find(|c| works(c)).ok_or_else(|| {
        Failure::Message(
            "cannot find clang\nInstall LLVM, or set COBBLR_CLANG to the path of clang".to_string(),
        )
    })
}

fn works(clang: &Path) -> bool {
    Command::new(clang)
        .arg("--version")
        .output()
        .is_ok_and(|o| o.status.success())
}

/// A temporary directory for intermediate files, deleted when dropped.
struct BuildDir {
    path: PathBuf,
}

impl BuildDir {
    fn create() -> Result<Self, Failure> {
        let path = env::temp_dir().join(format!("cobblr-{}", process::id()));
        fs::create_dir_all(&path)
            .map_err(|e| format!("cannot create `{}`: {}", path.display(), e))?;
        Ok(BuildDir { path })
    }

    fn write(&self, name: &str, text: &str) -> Result<PathBuf, Failure> {
        let path = self.path.join(name);
        fs::write(&path, text).map_err(|e| format!("cannot write `{}`: {}", path.display(), e))?;
        Ok(path)
    }
}

impl Drop for BuildDir {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.path);
    }
}
