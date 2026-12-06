//! Runs the compiler on every `.cblr` file in tests/run, tests/check and
//! tests/parse, and compares the result with the `.expect` file beside it.
//!
//! After an intended change, rewrite the expectations and review the diff:
//!
//!     UPDATE_EXPECT=1 cargo test          (bash)
//!     $env:UPDATE_EXPECT=1; cargo test    (PowerShell)
//!
//! tests/run needs clang.

use std::env;
use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

#[test]
fn run() {
    snapshots("run", &["run"]);
}

#[test]
fn check() {
    snapshots("check", &["check"]);
}

#[test]
fn parse() {
    snapshots("parse", &[]);
}

fn snapshots(folder: &str, command: &[&str]) {
    let dir = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("tests")
        .join(folder);
    let mut files: Vec<PathBuf> = fs::read_dir(&dir)
        .unwrap()
        .map(|entry| entry.unwrap().path())
        .filter(|path| path.extension().is_some_and(|e| e == "cblr"))
        .collect();
    files.sort();
    assert!(!files.is_empty(), "no tests in {}", dir.display());

    let update = env::var_os("UPDATE_EXPECT").is_some();
    let mut failures = Vec::new();
    for file in &files {
        let name = file.file_name().unwrap();
        // Run from the folder, so messages contain only the file's name.
        let output = Command::new(env!("CARGO_BIN_EXE_cobblr"))
            .current_dir(&dir)
            // Programs report memory they never freed, a compiler bug.
            .env("COBBLR_CHECK_LEAKS", "1")
            .args(command)
            .arg(name)
            .output()
            .unwrap();
        let actual = format!(
            "exit: {}\n--- stdout\n{}\n--- stderr\n{}\n",
            output.status.code().unwrap_or(-1),
            text(&output.stdout),
            text(&output.stderr),
        );

        let expect = file.with_extension("expect");
        if update {
            fs::write(&expect, actual).unwrap();
            continue;
        }
        let expected = fs::read(&expect).map(|bytes| text(&bytes)).ok();
        if expected.as_deref() != Some(actual.trim_end()) {
            failures.push(format!(
                "==== {}/{}\n-- expected\n{}\n-- actual\n{}",
                folder,
                name.to_string_lossy(),
                expected.as_deref().unwrap_or("(no .expect file)"),
                actual
            ));
        }
    }
    assert!(
        failures.is_empty(),
        "{} of {} failed\n{}",
        failures.len(),
        files.len(),
        failures.join("\n")
    );
}

/// Trailing whitespace and the platform's line endings are not significant.
fn text(bytes: &[u8]) -> String {
    String::from_utf8_lossy(bytes)
        .replace("\r\n", "\n")
        .trim_end()
        .to_string()
}
