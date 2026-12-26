//! Turns LLVM IR into an executable, with clang.

use crate::llvm::codegen::{self, CoroEnd};
use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::{self, Command};

const RUNTIME: &str = include_str!("../../runtime/cobblr_rt.c");

/// Compile the IR and the runtime into an executable.
pub fn link(dir: &BuildDir, ir: &str, output: &Path) -> Result<(), String> {
    let runtime_path = dir.write("cobblr_rt.c", RUNTIME)?;
    let clang = find_clang()?;

    // Apple numbers its clang differently from LLVM, so the version is only a
    // guess: where the declaration turns out to be wrong, try the others.
    let guess = CoroEnd::for_clang(clang.version);
    let others = CoroEnd::ALL.into_iter().filter(|form| *form != guess);
    let mut first_error = None;
    for form in std::iter::once(guess).chain(others) {
        let ir_path = dir.write("program.ll", &codegen::with_coro_end(ir, form))?;
        let result = Command::new(&clang.path)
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
            .map_err(|e| format!("cannot run `{}`: {}", clang.path.display(), e))?;
        if result.status.success() {
            return Ok(());
        }
        let stderr = String::from_utf8_lossy(&result.stderr).into_owned();
        let wrong_form = stderr.contains("llvm.coro.end");
        first_error.get_or_insert(format!("clang failed ({})\n{}", result.status, stderr));
        if !wrong_form {
            break;
        }
    }
    Err(first_error.unwrap_or_default())
}

/// The oldest clang that compiles what `codegen` writes.
const OLDEST_CLANG: u32 = 15;

/// The newest clang to look for under a name such as `clang-18`.
const NEWEST_CLANG: u32 = 30;

struct Clang {
    path: PathBuf,
    version: u32,
}

/// $COBBLR_CLANG if set, otherwise the PATH, then LLVM's usual location.
fn find_clang() -> Result<Clang, String> {
    if let Some(path) = env::var_os("COBBLR_CLANG") {
        let path = PathBuf::from(path);
        return match clang_version(&path) {
            Some(version) => Ok(Clang { path, version }),
            None => Err(format!("COBBLR_CLANG is set to `{}`, which does not run", path.display())),
        };
    }

    let mut candidates = vec![PathBuf::from("clang")];
    if cfg!(windows) {
        if let Some(dir) = env::var_os("ProgramFiles") {
            candidates.push(Path::new(&dir).join("LLVM").join("bin").join("clang.exe"));
        }
    } else {
        // Debian and Ubuntu install newer versions beside the default one.
        let versions = (OLDEST_CLANG..=NEWEST_CLANG).rev();
        candidates.extend(versions.map(|v| PathBuf::from(format!("clang-{}", v))));
    }
    let mut too_old = None;
    for path in candidates {
        match clang_version(&path) {
            Some(version) if version >= OLDEST_CLANG => return Ok(Clang { path, version }),
            Some(version) => too_old = too_old.or(Some(version)),
            None => {}
        }
    }
    let problem = match too_old {
        Some(version) => format!("clang {} is too old: Cobblr needs {} or later", version, OLDEST_CLANG),
        None => "cannot find clang".to_string(),
    };
    Err(format!(
        "{}\nInstall LLVM {} or later, or set COBBLR_CLANG to the path of clang",
        problem, OLDEST_CLANG
    ))
}

/// The major version of a clang, or `None` if it does not run.
fn clang_version(clang: &Path) -> Option<u32> {
    let output = Command::new(clang).arg("--version").output().ok()?;
    if !output.status.success() {
        return None;
    }
    let text = String::from_utf8_lossy(&output.stdout);
    let number = text.split_once("clang version ")?.1;
    number.split(|c: char| !c.is_ascii_digit()).next()?.parse().ok()
}

/// A temporary directory for intermediate files, deleted when dropped.
pub struct BuildDir {
    pub path: PathBuf,
}

impl BuildDir {
    pub fn create() -> Result<Self, String> {
        let path = env::temp_dir().join(format!("cobblr-{}", process::id()));
        fs::create_dir_all(&path)
            .map_err(|e| format!("cannot create `{}`: {}", path.display(), e))?;
        Ok(BuildDir { path })
    }

    fn write(&self, name: &str, text: &str) -> Result<PathBuf, String> {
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
