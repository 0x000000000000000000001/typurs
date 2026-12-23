import fs from 'node:fs';
import path from 'node:path';

export const locate = file => () => {
  let absolute;
  try { absolute = fs.realpathSync.native(file); }
  catch { absolute = path.resolve(file); }
  let directory = false;
  try { directory = fs.statSync(absolute).isDirectory(); }
  catch { /* Missing and inaccessible paths are handled by loadProject. */ }
  return { path: absolute, directory, base: directory ? absolute : path.dirname(absolute) };
};
export const resolvePath = base => name => {
  const segment = name.replaceAll('\\', '/');
  const resolved = path.normalize(path.isAbsolute(segment) ? segment : path.join(base, segment));
  if (resolved === path.parse(resolved).root) return resolved;
  const result = resolved.replace(/[\\/]$/, '');
  return result === '.' ? '' : result;
};
// Match the native ordering of UTF-8 filenames, including astral characters.
const sorted = files => files.sort((a, b) => Buffer.compare(Buffer.from(a), Buffer.from(b)));
export const enumerate = roots => accept => () => {
  const files = [], dirs = [], pending = [...roots], seen = new Set();
  try {
    while (pending.length) {
      const dir = pending.pop();
      if (seen.has(dir)) continue;
      seen.add(dir);
      let entries;
      try { entries = fs.readdirSync(dir, { withFileTypes: true }); }
      catch (error) {
        if (error.code === 'ENOENT') continue;
        throw error;
      }
      const names = [], kinds = [];
      for (const entry of entries) {
        const kind = entry.isSymbolicLink() ? 3 : entry.isFile() ? 1 : entry.isDirectory() ? 2 : 3;
        names.push(entry.name);
        kinds.push(kind);
        if (kind !== 1 && kind !== 2) continue;
        const directory = kind === 2;
        const file = path.join(dir, entry.name);
        if (accept(file)(directory)) (directory ? pending : files).push(file);
      }
      dirs.push({ dir, names, kinds });
    }
    return { files: sorted(files), dirs, error: '' };
  } catch (error) { return { files: sorted(files), dirs, error: error.message }; }
};
