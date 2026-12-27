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
pub fn cleanExit() -> bool {
    std::env::var_os("MIMALLOC_SHOW_STATS").is_some()
        || std::env::var_os("LLVM_PROFILE_FILE").is_some()
}

pub fn exitStatus(code: i32) {
    use std::io::Write;
    let _ = std::io::stdout().flush();
    let _ = std::io::stderr().flush();
    if std::env::var_os("MIMALLOC_SHOW_STATS").is_some()
        || std::env::var_os("LLVM_PROFILE_FILE").is_some()
    {
        std::process::exit(code);
    }
    #[cfg(unix)]
    {
        extern "C" {
            fn _exit(status: i32) -> !;
        }
        unsafe { _exit(code) }
    }
    #[cfg(not(unix))]
    {
        std::process::exit(code);
    }
}

pub struct ReadResult {
    pub text: String,
    pub error: String,
}

pub struct DirResult {
    pub status: i32,
    pub names: Vec<String>,
    pub kinds: Vec<i32>,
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

pub fn readDir(path: &str) -> DirResult {
    match std::fs::read_dir(path) {
        Ok(entries) => {
            let mut names = Vec::new();
            let mut kinds = Vec::new();
            for entry in entries {
                let Ok(entry) = entry else { continue };
                let name = match entry.file_name().into_string() {
                    Ok(s) => s,
                    Err(os) => os.to_string_lossy().into_owned(),
                };
                let kind = match entry.file_type() {
                    Ok(ft) if ft.is_symlink() => 3,
                    Ok(ft) if ft.is_file() => 1,
                    Ok(ft) if ft.is_dir() => 2,
                    _ => 3,
                };
                names.push(name);
                kinds.push(kind);
            }
            DirResult {
                status: 0,
                names,
                kinds,
            }
        }
        Err(e) => {
            use std::io::ErrorKind;
            let status = match e.kind() {
                ErrorKind::NotFound | ErrorKind::NotADirectory => 1,
                _ => 2,
            };
            DirResult {
                status,
                names: Vec::new(),
                kinds: Vec::new(),
            }
        }
    }
}

pub fn fileExists(path: &str) -> bool {
    Path::new(path).is_file()
}

pub fn exePath() -> String {
    std::env::current_exe()
        .ok()
        .and_then(|p| p.to_str().map(|s| s.to_owned()))
        .unwrap_or_default()
}

pub fn writeText(path: &str, text: &str) -> String {
    let dst = Path::new(path);
    let result = match std::fs::write(dst, text) {
        Ok(()) => Ok(()),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => {
            let parent = dst.parent().unwrap_or(Path::new(""));
            if parent.as_os_str().is_empty() {
                Err(e)
            } else {
                std::fs::create_dir_all(parent).and_then(|_| std::fs::write(dst, text))
            }
        }
        Err(e) => Err(e),
    };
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
    if !path.is_empty()
        && !path.starts_with('/')
        && !path.as_bytes().contains(&b'\\')
        && !file.ends_with('/')
        && !file.as_bytes().contains(&b'\\')
    {
        return match file.rfind('/') {
            Some(0) => {
                let mut out = String::with_capacity(1 + path.len());
                out.push('/');
                out.push_str(path);
                out
            }
            Some(idx) => {
                let mut out = String::with_capacity(idx + 1 + path.len());
                out.push_str(&file[..idx]);
                out.push('/');
                out.push_str(path);
                out
            }
            None => path.to_owned(),
        };
    }
    Path::new(file)
        .parent()
        .unwrap_or(Path::new(""))
        .join(path)
        .to_string_lossy()
        .into_owned()
}
