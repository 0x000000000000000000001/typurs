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
  const files = [], pending = [...roots], seen = new Set();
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
      for (const entry of entries) {
        const directory = entry.isDirectory();
        if (!directory && !entry.isFile()) continue;
        const file = path.join(dir, entry.name);
        if (accept(file)(directory)) (directory ? pending : files).push(file);
      }
    }
    return { files: sorted(files), error: '' };
  } catch (error) { return { files: sorted(files), error: error.message }; }
};
