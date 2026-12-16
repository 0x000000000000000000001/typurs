// The compiler owns option parsing, module semantics and diagnostics.
// This boundary handles the operating system and native path operations.
use std::path::{Path, PathBuf};

pub fn argv() -> Vec<String> {
    std::env::args_os()
        .skip(1)
        .map(|s| s.to_string_lossy().into_owned())
        .collect()
}

pub fn stdout(s: &str) {
    println!("{s}");
}
pub fn stderr(s: &str) {
    eprintln!("{s}");
}
pub fn exitStatus(code: i32) {
    std::process::exit(code);
}

pub struct ReadResult {
    pub text: String,
    pub error: String,
}

pub fn readText(path: &str) -> ReadResult {
    match std::fs::read_to_string(path) {
        Ok(text) => ReadResult {
            text,
            error: String::new(),
        },
        Err(e) => ReadResult {
            text: String::new(),
            error: e.to_string(),
        },
    }
}

pub fn fileExists(path: &str) -> bool {
    Path::new(path).is_file()
}

pub fn writeText(path: &str, text: &str) -> String {
    let dst = Path::new(path);
    let result = std::fs::create_dir_all(dst.parent().unwrap_or(Path::new("")))
        .and_then(|_| std::fs::write(dst, text));
    result.err().map(|e| e.to_string()).unwrap_or_default()
}

fn absolute(path: &str) -> PathBuf {
    std::fs::canonicalize(path).unwrap_or_else(|_| PathBuf::from(path))
}

pub fn commonDir(files: Vec<String>) -> String {
    let Some(first) = files.first() else {
        return String::new();
    };
    let mut root = PathBuf::from(first);
    root.pop();
    for file in &files[1..] {
        let path = Path::new(file);
        while !path.starts_with(&root) && root.pop() {}
    }
    root.to_string_lossy().into_owned()
}

pub fn outputPath(root: &str, dir: &str, file: &str, extension: &str) -> String {
    let mut path = if dir.is_empty() {
        PathBuf::from(file)
    } else {
        let full = Path::new(file);
        let Ok(relative) = full.strip_prefix(root) else {
            return String::new();
        };
        Path::new(dir).join(relative)
    };
    path.set_extension(extension);
    path.to_string_lossy().into_owned()
}

pub fn canonical(file: &str) -> String {
    absolute(file).to_string_lossy().into_owned()
}

pub fn relativeTo(file: &str, path: &str) -> String {
    Path::new(file)
        .parent()
        .unwrap_or(Path::new(""))
        .join(path)
        .to_string_lossy()
        .into_owned()
}
