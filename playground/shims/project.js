// Browser/in-memory replacement for Typurs.Project/foreign.js.
import {
  compareUtf8,
  dirnamePosix,
  isAbsolute,
  isDirectory,
  joinPosix,
  listDir,
  normalizePosix,
  resolvePosix,
  stripTrailingSlash,
} from './vfs.js';

export const locate = file => () => {
  const absolute = resolvePosix(file);
  const directory = isDirectory(absolute);
  return { path: absolute, directory, base: directory ? absolute : dirnamePosix(absolute) };
};

export const resolvePath = base => name => {
  const segment = String(name).replaceAll('\\', '/');
  const resolved = normalizePosix(isAbsolute(segment) ? segment : joinPosix(base, segment));
  if (resolved === '/') return '/';
  const result = stripTrailingSlash(resolved);
  return result === '.' ? '' : result;
};

const sorted = files => files.sort(compareUtf8);

export const enumerate = roots => accept => () => {
  const files = [];
  const dirs = [];
  const pending = [...roots];
  const seen = new Set();
  try {
    while (pending.length) {
      const dir = pending.pop();
      if (seen.has(dir)) continue;
      seen.add(dir);
      const listed = listDir(dir);
      if (listed.status !== 0) continue;
      const { names, kinds } = listed;
      for (let i = 0; i < names.length; i++) {
        const kind = kinds[i];
        if (kind !== 1 && kind !== 2) continue;
        const directory = kind === 2;
        const file = joinPosix(dir, names[i]);
        if (accept(file)(directory)) {
          (directory ? pending : files).push(file);
        }
      }
      dirs.push({ dir, names, kinds });
    }
    return { files: sorted(files), dirs, error: '' };
  } catch (error) {
    return { files: sorted(files), dirs, error: error && error.message ? error.message : String(error) };
  }
};
