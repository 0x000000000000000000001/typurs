// Browser/in-memory replacement for Typurs.System/foreign.js.
import {
  dirnamePosix,
  extnamePosix,
  getFile,
  hasFile,
  isAbsolute,
  joinPosix,
  listDir,
  pushStderr,
  pushStdout,
  relativePosix,
  resolvePosix,
  setExitCode,
  writeOutputFile,
} from './vfs.js';

export const argv = () => [];
export const stdout = text => () => pushStdout(text);
export const stderr = text => () => pushStderr(text);
export const exitStatus = status => () => setExitCode(status);
export const cleanExit = () => false;

export const readText = file => () => {
  const content = getFile(file);
  if (content === undefined) {
    return { text: '', error: `ENOENT: no such file or directory, open '${file}'` };
  }
  return { text: content, error: '' };
};

export const readDir = dir => () => listDir(dir);

export const writeText = file => text => () => {
  writeOutputFile(file, text);
  return '';
};

export const fileExists = file => () => hasFile(file);

export const canonical = file => () => resolvePosix(file);

export const relativeTo = file => name =>
  isAbsolute(name) ? resolvePosix(name) : joinPosix(dirnamePosix(file), name);

function outside(relative) {
  return relative === '..' || relative.startsWith('../') || isAbsolute(relative);
}

export const commonDir = files => {
  if (!files.length) return '';
  let root = dirnamePosix(files[0]);
  for (const file of files) {
    while (outside(relativePosix(root, file))) {
      const parent = dirnamePosix(root);
      if (parent === root) return '';
      root = parent;
    }
  }
  return root === '.' ? '' : root;
};

export const outputPath = root => dir => file => extension => {
  const relative = dir ? relativePosix(root, file) : file;
  if (dir && outside(relative)) return '';
  const out = dir ? joinPosix(dir, relative) : relative;
  return out.slice(0, out.length - extnamePosix(out).length) + '.' + extension;
};
