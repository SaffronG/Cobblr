//! `cobblr new`, which starts a project, and config.toml, which configures one.

use std::fs;
use std::io::{ErrorKind, Write};
use std::path::Path;

/// The file beside a program's source that configures it.
const CONFIG: &str = "config.toml";

const MAIN: &str = include_str!("templates/main.cblr");
const GITIGNORE: &str = include_str!("templates/gitignore");

/// What `cobblr build` makes of a project.
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum BuildType {
    Exe,
    Llvm,
}

impl BuildType {
    fn parse(name: &str) -> Result<Self, String> {
        match name {
            "exe" | "bin" => Ok(BuildType::Exe),
            "llvm" => Ok(BuildType::Llvm),
            "lib" => Err("the project type `lib` is not supported yet: use exe, bin or llvm".to_string()),
            _ => Err(format!("unknown project type `{}`: use exe, bin or llvm", name)),
        }
    }

    fn name(self) -> &'static str {
        match self {
            BuildType::Exe => "exe",
            BuildType::Llvm => "llvm",
        }
    }
}

/// The type set by the config.toml beside `source`: an executable if there is
/// no such file, or it does not say.
pub fn build_type(source: &Path) -> Result<BuildType, String> {
    let path = source.with_file_name(CONFIG);
    let text = match fs::read_to_string(&path) {
        Ok(text) => text,
        Err(e) if e.kind() == ErrorKind::NotFound => return Ok(BuildType::Exe),
        Err(e) => return Err(format!("cannot read `{}`: {}", path.display(), e)),
    };
    parse_build_type(&text).map_err(|e| format!("in `{}`: {}", path.display(), e))
}

fn parse_build_type(conf: &str) -> Result<BuildType, String> {
    let conf: toml::Table = conf.parse().map_err(|e: toml::de::Error| e.to_string())?;
    let Some(build) = conf.get("build") else {
        return Ok(BuildType::Exe);
    };
    let build = build.as_table().ok_or("`build` must be a table")?;
    match build.get("type") {
        Some(name) => BuildType::parse(name.as_str().ok_or("`build.type` must be a string")?),
        None => Ok(BuildType::Exe),
    }
}

/// `cobblr new <project_name> [-t <type>]` and `cobblr new gitignore`.
pub fn new(args: &[String]) -> Result<(), String> {
    let mut name = None;
    let mut build_type = None;
    let mut args = args.iter();
    while let Some(arg) = args.next() {
        match arg.as_str() {
            "-t" => {
                let value = args.next().ok_or("-t needs a project type: exe, bin or llvm")?;
                build_type = Some(BuildType::parse(value)?);
            }
            flag if flag.starts_with('-') => return Err(format!("unknown option `{}`", flag)),
            value if name.is_none() => name = Some(value),
            extra => return Err(format!("unexpected argument `{}`", extra)),
        }
    }
    match name {
        None | Some("") => Err("Must provide a project name".to_string()),
        Some("gitignore") if build_type.is_some() => {
            Err("`cobblr new gitignore` takes no project type".to_string())
        }
        Some("gitignore") => {
            write_new(Path::new(".gitignore"), GITIGNORE)?;
            println!("Created .gitignore");
            Ok(())
        }
        Some(name) => new_project(name, build_type.unwrap_or(BuildType::Exe)),
    }
}

fn new_project(name: &str, build_type: BuildType) -> Result<(), String> {
    // The name is that of a folder, and is written in config.toml.
    let valid = name.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
        && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-');
    if !valid {
        return Err(format!(
            "`{}` cannot be a project name: use letters, digits, `_` and `-`, starting with a letter or `_`",
            name
        ));
    }
    let dir = Path::new(name);
    fs::create_dir(dir).map_err(|e| match e.kind() {
        ErrorKind::AlreadyExists => format!("`{}` already exists", name),
        _ => format!("cannot create `{}`: {}", name, e),
    })?;
    write_new(&dir.join("main.cblr"), MAIN)?;
    write_new(&dir.join(CONFIG), &conf(name, build_type))?;
    println!("Created {0}\nRun it with: cobblr run {0}/main.cblr", name);
    Ok(())
}

fn conf(name: &str, build_type: BuildType) -> String {
    format!(
        "\
# Cobblr reads only `build.type` so far.

[project]
name = \"{}\"
version = \"0.1.0\"

[build]
# What `cobblr build` writes: \"exe\" (or \"bin\") for an executable, or \"llvm\"
# for LLVM IR. `cobblr build --emit-llvm` always writes LLVM IR.
type = \"{}\"
",
        name,
        build_type.name()
    )
}

/// Write a file, unless there is one already.
fn write_new(path: &Path, text: &str) -> Result<(), String> {
    fs::File::create_new(path)
        .and_then(|mut file| file.write_all(text.as_bytes()))
        .map_err(|e| match e.kind() {
            ErrorKind::AlreadyExists => format!("`{}` already exists", path.display()),
            _ => format!("cannot write `{}`: {}", path.display(), e),
        })
}
