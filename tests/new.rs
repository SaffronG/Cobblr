//! Tests `cobblr new`, and that `cobblr build` follows config.toml. Needs clang.

use std::fs;
use std::path::{Path, PathBuf};
use std::process::Command;

/// An empty folder for one test.
fn folder(test: &str) -> PathBuf {
    let dir = Path::new(env!("CARGO_TARGET_TMPDIR")).join(test);
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).unwrap();
    dir
}

/// The exit code, stdout and stderr of a command.
fn cobblr(dir: &Path, args: &[&str]) -> (i32, String, String) {
    let output = Command::new(env!("CARGO_BIN_EXE_cobblr"))
        .current_dir(dir)
        .args(args)
        .output()
        .unwrap();
    let text = |bytes| String::from_utf8(bytes).unwrap().replace("\r\n", "\n");
    (output.status.code().unwrap(), text(output.stdout), text(output.stderr))
}

#[track_caller]
fn fails(dir: &Path, args: &[&str], message: &str) {
    let (code, _, stderr) = cobblr(dir, args);
    assert_eq!(code, 1);
    assert!(stderr.contains(message), "{}", stderr);
}

#[test]
fn a_new_project_runs() {
    let dir = folder("runs");
    assert_eq!(cobblr(&dir, &["new", "demo"]).0, 0);
    let (code, stdout, stderr) = cobblr(&dir, &["run", "demo/main.cblr"]);
    assert_eq!((code, stderr.as_str()), (0, ""));
    assert_eq!(stdout, "1 + 2 = 3\n1 + 2 + 3 = 6\ndoubled: [2, 4, 6]\nthe total is six\n");
}

#[test]
fn the_type_decides_what_build_writes() {
    let dir = folder("types");
    let exe = format!("main{}", std::env::consts::EXE_SUFFIX);
    for (flag, stored, output) in
        [("exe", "exe", exe.as_str()), ("bin", "exe", exe.as_str()), ("llvm", "llvm", "main.ll")]
    {
        assert_eq!(cobblr(&dir, &["new", "-t", flag, flag]).0, 0);
        let project = dir.join(flag);
        let conf = fs::read_to_string(project.join("config.toml")).unwrap();
        assert!(conf.contains(&format!("\ntype = \"{}\"\n", stored)), "{}", conf);
        assert_eq!(cobblr(&project, &["build", "main.cblr"]).0, 0);
        assert!(project.join(output).is_file());
        assert_eq!(fs::read_dir(&project).unwrap().count(), 3);
    }
}

#[test]
fn a_bad_conf_is_an_error() {
    let dir = folder("bad_conf");
    assert_eq!(cobblr(&dir, &["new", "demo"]).0, 0);
    for (conf, message) in [
        ("[build", "config.toml"),
        ("build = 1", "`build` must be a table"),
        ("[build]\ntype = 1", "`build.type` must be a string"),
        ("[build]\ntype = \"lib\"", "not supported yet"),
        ("[build]\ntype = \"x\"", "unknown project type `x`"),
    ] {
        fs::write(dir.join("demo/config.toml"), conf).unwrap();
        fails(&dir, &["build", "demo/main.cblr"], message);
    }
}

#[test]
fn bad_arguments_create_nothing() {
    let dir = folder("bad_arguments");
    fails(&dir, &["new"], "Must provide a project name");
    fails(&dir, &["new", "-t", "exe"], "Must provide a project name");
    fails(&dir, &["new", "demo", "-t"], "-t needs a project type");
    fails(&dir, &["new", "demo", "-t", "lib"], "not supported yet");
    fails(&dir, &["new", "demo", "-t", "dll"], "unknown project type `dll`");
    fails(&dir, &["new", "demo", "other"], "unexpected argument `other`");
    fails(&dir, &["new", "../demo"], "cannot be a project name");
    fails(&dir, &["new", "gitignore", "-t", "exe"], "takes no project type");
    assert_eq!(fs::read_dir(&dir).unwrap().count(), 0);
}

#[test]
fn nothing_is_overwritten() {
    let dir = folder("overwrite");
    fs::create_dir(dir.join("demo")).unwrap();
    fails(&dir, &["new", "demo"], "`demo` already exists");
    assert_eq!(cobblr(&dir, &["new", "gitignore"]).0, 0);
    assert!(fs::read_to_string(dir.join(".gitignore")).unwrap().contains("*.ll"));
    fs::write(dir.join(".gitignore"), "mine").unwrap();
    fails(&dir, &["new", "gitignore"], "already exists");
    assert_eq!(fs::read_to_string(dir.join(".gitignore")).unwrap(), "mine");
}
