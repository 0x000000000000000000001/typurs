// In-memory POSIX virtual filesystem for running typurs in the browser (and sandboxed tests).
// Implements the minimal path, directory, and file semantics expected by Typurs.System and Typurs.Project.

const encoder = new TextEncoder();

export const WORKSPACE_ROOT = '/workspace';

const files = new Map();
const written = new Map();
const logs = { stdout: [], stderr: [] };
let exitCode = 0;

export function normalizePosix(input) {
  if (!input) return '.';
  const raw = String(input).replaceAll('\\', '/');
  const isAbs = raw.startsWith('/');
  const trailingSlash = raw.length > 1 && raw.endsWith('/');
  const parts = raw.split('/');
  const stack = [];
  for (const part of parts) {
    if (!part || part === '.') continue;
    if (part === '..') {
      if (stack.length > 0 && stack[stack.length - 1] !== '..') {
        stack.pop();
      } else if (!isAbs) {
        stack.push('..');
      }
    } else {
      stack.push(part);
    }
  }
  let out = (isAbs ? '/' : '') + stack.join('/');
  if (!out) out = isAbs ? '/' : '.';
  if (trailingSlash && out !== '/' && out !== '.') out += '/';
  return out;
}

export function stripTrailingSlash(p) {
  if (p === '/') return '/';
  return p.endsWith('/') ? p.slice(0, -1) : p;
}

export function isAbsolute(p) {
  return typeof p === 'string' && p.replaceAll('\\', '/').startsWith('/');
}

export function joinPosix(...parts) {
  const filtered = parts.filter(p => p !== undefined && p !== null && p !== '');
  if (filtered.length === 0) return '.';
  return normalizePosix(filtered.join('/'));
}

export function resolvePosix(...parts) {
  let acc = '';
  for (let i = parts.length - 1; i >= 0; i--) {
    const seg = String(parts[i] ?? '').replaceAll('\\', '/');
    if (!seg) continue;
    acc = acc ? seg + '/' + acc : seg;
    if (seg.startsWith('/')) break;
  }
  if (!acc.startsWith('/')) {
    acc = WORKSPACE_ROOT + (acc ? '/' + acc : '');
  }
  return stripTrailingSlash(normalizePosix(acc));
}

export function dirnamePosix(p) {
  const clean = stripTrailingSlash(normalizePosix(p));
  if (clean === '/') return '/';
  const idx = clean.lastIndexOf('/');
  if (idx === -1) return '.';
  if (idx === 0) return '/';
  return clean.slice(0, idx);
}

export function extnamePosix(p) {
  const clean = stripTrailingSlash(normalizePosix(p));
  const slash = clean.lastIndexOf('/');
  const base = slash === -1 ? clean : clean.slice(slash + 1);
  const dot = base.lastIndexOf('.');
  if (dot <= 0) return '';
  return base.slice(dot);
}

export function relativePosix(from, to) {
  const f = stripTrailingSlash(resolvePosix(from));
  const t = stripTrailingSlash(resolvePosix(to));
  if (f === t) return '';
  const fParts = f === '/' ? [] : f.slice(1).split('/');
  const tParts = t === '/' ? [] : t.slice(1).split('/');
  let i = 0;
  while (i < fParts.length && i < tParts.length && fParts[i] === tParts[i]) i++;
  const up = new Array(fParts.length - i).fill('..');
  return [...up, ...tParts.slice(i)].join('/');
}

export function compareUtf8(a, b) {
  if (a === b) return 0;
  const ba = encoder.encode(a);
  const bb = encoder.encode(b);
  const len = Math.min(ba.length, bb.length);
  for (let i = 0; i < len; i++) {
    if (ba[i] !== bb[i]) return ba[i] - bb[i];
  }
  return ba.length - bb.length;
}

export function resetVfs(fileMap = {}) {
  files.clear();
  written.clear();
  logs.stdout.length = 0;
  logs.stderr.length = 0;
  exitCode = 0;
  for (const [rawPath, content] of Object.entries(fileMap)) {
    const abs = resolvePosix(WORKSPACE_ROOT, rawPath);
    files.set(abs, String(content));
  }
}

export function getFile(path) {
  const abs = resolvePosix(path);
  return files.has(abs) ? files.get(abs) : undefined;
}

export function hasFile(path) {
  return files.has(resolvePosix(path));
}

export function isDirectory(path) {
  const abs = stripTrailingSlash(resolvePosix(path));
  if (abs === '/' || abs === WORKSPACE_ROOT) return true;
  if (files.has(abs)) return false;
  const prefix = abs + '/';
  for (const key of files.keys()) {
    if (key.startsWith(prefix)) return true;
  }
  return false;
}

export function listDir(path) {
  const abs = stripTrailingSlash(resolvePosix(path));
  if (files.has(abs)) return { status: 1, names: [], kinds: [] };
  const prefix = abs === '/' ? '/' : abs + '/';
  const entries = new Map(); // name -> kind (1 = file, 2 = directory)
  let foundAny = abs === '/' || abs === WORKSPACE_ROOT;
  for (const key of files.keys()) {
    if (!key.startsWith(prefix)) continue;
    foundAny = true;
    const rest = key.slice(prefix.length);
    const slash = rest.indexOf('/');
    if (slash === -1) {
      entries.set(rest, 1);
    } else {
      const dirName = rest.slice(0, slash);
      if (!entries.has(dirName)) entries.set(dirName, 2);
    }
  }
  if (!foundAny) return { status: 1, names: [], kinds: [] };
  const names = Array.from(entries.keys()).sort(compareUtf8);
  const kinds = names.map(name => entries.get(name));
  return { status: 0, names, kinds };
}

export function writeOutputFile(path, text) {
  const abs = resolvePosix(path);
  written.set(abs, String(text));
  files.set(abs, String(text));
}

export function getWrittenFiles() {
  return Object.fromEntries(written.entries());
}

export function pushStdout(text) {
  logs.stdout.push(String(text));
}

export function pushStderr(text) {
  logs.stderr.push(String(text));
}

export function setExitCode(status) {
  exitCode = status;
}

export function getExitCode() {
  return exitCode;
}
