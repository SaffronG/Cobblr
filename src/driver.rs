//! The `build`, `run` and `check` commands.

use crate::ast;
use crate::diagnostics::{self, Diagnostic};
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
  cobblr run <file>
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
}

impl Options {
    fn parse(args: &[String], is_build: bool) -> Result<Self, Failure> {
        let mut file = None;
        let mut output = None;
        let mut emit_llvm = false;
        let mut args = args.iter();
        while let Some(arg) = args.next() {
            match arg.as_str() {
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

/// A checked program and the text it came from.
struct Compiled {
    source: String,
    program: typed::Program,
}

pub fn parse(source: &str) -> Result<ast::Program, Diagnostic> {
    cobblr::ProgramParser::new()
        .parse(Lexer::new(source))
        .map_err(|e| diagnostics::from_parse_error(e, source))
}

fn compile(file: &str) -> Result<Compiled, Failure> {
    let source =
        fs::read_to_string(file).map_err(|e| format!("cannot read `{}`: {}", file, e))?;

    let checked = parse(&source)
        .map_err(|e| vec![e])
        .and_then(|ast| type_checker::type_check(&ast));
    match checked {
        Ok(program) => Ok(Compiled { source, program }),
        Err(errors) => {
            for error in &errors {
                error.emit(file, &source);
                eprintln!();
            }
            let plural = if errors.len() == 1 { "" } else { "s" };
            eprintln!("{} error{} in {}", errors.len(), plural, file);
            Err(Failure::Reported)
        }
    }
}

fn build(options: &Options) -> Result<(), Failure> {
    let compiled = compile(&options.file)?;
    let ir = codegen::emit(&compiled.program, &options.file, &compiled.source);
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
    let ir = codegen::emit(&compiled.program, &options.file, &compiled.source);
    let dir = BuildDir::create()?;
    let exe = dir
        .path
        .join("program")
        .with_extension(env::consts::EXE_EXTENSION);
    link(&dir, &ir, &exe)?;
    let status = Command::new(&exe)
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
        .args([&ir_path, &runtime_path])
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
