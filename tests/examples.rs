//! Runs every program in examples, so that they keep up with the language.
//! Needs clang.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

fn examples() -> PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).join("examples")
}

/// What an example prints to stdout and stderr.
fn run(file: &Path, args: &[&str]) -> (String, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_cobblr"))
        .env("COBBLR_CHECK_LEAKS", "1")
        .arg("run")
        .arg(file)
        .arg("--")
        .args(args)
        .output()
        .unwrap();
    let text = |bytes| String::from_utf8(bytes).unwrap().trim_end().to_string();
    let (stdout, stderr) = (text(output.stdout), text(output.stderr));
    assert!(output.status.success(), "{} failed:\n{}", file.display(), stderr);
    (stdout, stderr)
}

#[test]
fn every_example_runs() {
    let mut count = 0;
    for entry in fs::read_dir(examples()).unwrap() {
        let path = entry.unwrap().path();
        if path.extension().is_some_and(|e| e == "cblr") {
            run(&path, &[]);
            count += 1;
        }
    }
    assert!(count > 0);
}

#[test]
fn wc_counts_words() {
    let wc = examples().join("wc.cblr");
    assert_eq!(run(&wc, &["some  words to count"]).0, "Word count: 4");
    assert_eq!(run(&wc, &[]).1, "error: give the text to count, in quotes");
    assert_eq!(run(&wc, &["  "]).1, "error: the text cannot be empty");
    assert_eq!(run(&wc, &["a", "b"]).1, "error: expected 1 argument, found 2");
}
