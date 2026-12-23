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

#[inline]
fn is_clean_segments(b: &[u8]) -> bool {
    if b.is_empty() || b[b.len() - 1] == b'/' {
        return false;
    }
    let mut prev_slash = true;
    let mut dots: i8 = 0;
    for &c in b {
        if c == b'\\' {
            return false;
        }
        if c == b'/' {
            if prev_slash || dots == 1 || dots == 2 {
                return false;
            }
            prev_slash = true;
            dots = 0;
        } else if c == b'.' {
            dots = if dots >= 0 && dots < 3 { dots + 1 } else { -1 };
            prev_slash = false;
        } else {
            prev_slash = false;
            dots = -1;
        }
    }
    dots != 1 && dots != 2
}

#[inline]
fn is_clean_abs(s: &str) -> bool {
    let b = s.as_bytes();
    b.len() > 1 && b[0] == b'/' && is_clean_segments(&b[1..])
}

#[inline]
fn is_simple_rel(s: &str) -> bool {
    let b = s.as_bytes();
    !b.is_empty() && b[0] != b'/' && is_clean_segments(b)
}

pub fn resolvePath(base: &str, name: &str) -> String {
    if is_clean_abs(base) {
        if name.is_empty() {
            return base.to_owned();
        }
        if name == ".." {
            if let Some(idx) = base.rfind('/') {
                return if idx == 0 {
                    "/".to_owned()
                } else {
                    base[..idx].to_owned()
                };
            }
        } else if is_simple_rel(name) {
            let mut out = String::with_capacity(base.len() + 1 + name.len());
            out.push_str(base);
            out.push('/');
            out.push_str(name);
            return out;
        }
    } else if base == "/" && is_simple_rel(name) {
        let mut out = String::with_capacity(1 + name.len());
        out.push('/');
        out.push_str(name);
        return out;
    }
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

pub struct DirEntryList {
    pub dir: String,
    pub names: Vec<String>,
    pub kinds: Vec<i32>,
}

pub struct Discovery {
    pub files: Vec<String>,
    pub dirs: Vec<DirEntryList>,
    pub error: String,
}

fn read_dir_entries(dir: &Path) -> io::Result<(Option<DirEntryList>, Vec<(PathBuf, String, bool)>)> {
    let entries = match std::fs::read_dir(dir) {
        Ok(items) => items,
        Err(e) if e.kind() == io::ErrorKind::NotFound => return Ok((None, Vec::new())),
        Err(e) => return Err(e),
    };
    let mut out = Vec::new();
    let mut names = Vec::new();
    let mut kinds = Vec::new();
    for entry in entries {
        let entry = entry?;
        let ft = entry.file_type()?;
        let kind = if ft.is_symlink() { 3 } else if ft.is_file() { 1 } else if ft.is_dir() { 2 } else { 3 };
        names.push(entry.file_name().to_string_lossy().into_owned());
        kinds.push(kind);
        // Never follow symlinks during recursive discovery.
        if kind == 1 || kind == 2 {
            let path = entry.path();
            let text = path.to_string_lossy().into_owned();
            out.push((path, text, kind == 2));
        }
    }
    Ok((Some(DirEntryList { dir: dir.to_string_lossy().into_owned(), names, kinds }), out))
}

pub fn enumerate(roots: Vec<String>, accept: impl Fn(String, bool) -> bool) -> Discovery {
    let (mut files, mut dirs, mut seen) = (Vec::new(), Vec::new(), std::collections::HashSet::new());
    let init: Vec<PathBuf> = roots.into_iter().map(PathBuf::from).filter(|d| seen.insert(d.clone())).collect();
    if init.is_empty() { return Discovery { files, dirs, error: String::new() }; }
    let max_workers = if cfg!(target_os = "macos") { 4 } else { 8 };
    let mut in_flight = init.len();
    let (tx_res, rx_res) = std::sync::mpsc::channel();
    let work = (std::sync::Mutex::new((init, false)), std::sync::Condvar::new());
    let result = std::thread::scope(|s| -> io::Result<()> {
        for _ in 0..max_workers {
            let (tx, work) = (tx_res.clone(), &work);
            s.spawn(move || loop {
                let dir = {
                    let mut g = work.0.lock().unwrap_or_else(|e| e.into_inner());
                    while g.0.is_empty() && !g.1 { g = work.1.wait(g).unwrap_or_else(|e| e.into_inner()); }
                    match g.0.pop() { Some(d) => d, None => return }
                };
                let _ = tx.send(read_dir_entries(&dir));
            });
        }
        drop(tx_res);
        let mut err: Option<io::Error> = None;
        while in_flight > 0 {
            let Ok(item) = rx_res.recv() else { break };
            in_flight -= 1;
            if err.is_some() { continue; }
            match item {
                Err(e) => {
                    err = Some(e);
                    let mut g = work.0.lock().unwrap_or_else(|e| e.into_inner());
                    in_flight -= g.0.len();
                    g.0.clear();
                    g.1 = true;
                    work.1.notify_all();
                }
                Ok((listing, entries)) => {
                    if let Some(d) = listing { dirs.push(d); }
                    let mut next = Vec::new();
                    for (path, text, is_dir) in entries {
                        if accept(text.clone(), is_dir) {
                            if is_dir { if seen.insert(path.clone()) { next.push(path); } }
                            else { files.push(text); }
                        }
                    }
                    if !next.is_empty() {
                        in_flight += next.len();
                        work.0.lock().unwrap_or_else(|e| e.into_inner()).0.extend(next);
                        work.1.notify_all();
                    }
                }
            }
        }
        work.0.lock().unwrap_or_else(|e| e.into_inner()).1 = true;
        work.1.notify_all();
        err.map_or(Ok(()), Err)
    });
    files.sort_unstable();
    Discovery { files, dirs, error: result.err().map(|e| e.to_string()).unwrap_or_default() }
}
