// Filesystem operations only. The caller owns configuration, patterns,
// extension filtering and directory pruning.
use std::io;
use std::path::{Component, Path, PathBuf};

pub struct Location {
    pub path: String,
    pub base: String,
    pub directory: bool,
}

pub fn locate(path: &str) -> Location {
    let path = Path::new(path);
    let absolute = std::fs::canonicalize(path)
        .or_else(|_| std::path::absolute(path))
        .unwrap_or_else(|_| path.to_owned());
    let directory = absolute.is_dir();
    let base = if directory {
        absolute.as_path()
    } else {
        absolute.parent().unwrap_or(&absolute)
    };
    Location {
        path: absolute.to_string_lossy().into_owned(),
        base: base.to_string_lossy().into_owned(),
        directory,
    }
}

pub fn resolvePath(base: &str, name: &str) -> String {
    let mut result = PathBuf::new();
    for component in Path::new(base).join(name.replace('\\', "/")).components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                // Keep leading ".." segments of relative inputs. The
                // filesystem root is the only boundary that absorbs them.
                if result.file_name().is_some() {
                    result.pop();
                } else if !result.has_root() {
                    result.push("..");
                }
            }
            other => result.push(other),
        }
    }
    result.to_string_lossy().into_owned()
}

pub struct Discovery {
    pub files: Vec<String>,
    pub error: String,
}

pub fn enumerate(roots: Vec<String>, accept: impl Fn(String, bool) -> bool) -> Discovery {
    let mut files = Vec::new();
    let mut dirs: Vec<PathBuf> = roots.into_iter().map(PathBuf::from).collect();
    let mut seen = std::collections::HashSet::new();
    let result = (|| -> io::Result<()> {
        while let Some(dir) = dirs.pop() {
            if !seen.insert(dir.clone()) {
                continue;
            }
            let entries = match std::fs::read_dir(&dir) {
                Ok(items) => items,
                Err(e) if e.kind() == io::ErrorKind::NotFound => continue,
                Err(e) => return Err(e),
            };
            for entry in entries {
                let entry = entry?;
                let kind = entry.file_type()?;
                // Never follow symlinks during recursive discovery.
                if !kind.is_dir() && !kind.is_file() {
                    continue;
                }
                let path = entry.path();
                let text = path.to_string_lossy().into_owned();
                if accept(text.clone(), kind.is_dir()) {
                    if kind.is_dir() {
                        dirs.push(path);
                    } else {
                        files.push(text);
                    }
                }
            }
        }
        Ok(())
    })();
    files.sort_unstable();
    Discovery {
        files,
        error: result.err().map(|e| e.to_string()).unwrap_or_default(),
    }
}
