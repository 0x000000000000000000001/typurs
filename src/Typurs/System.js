import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

export const argv = () => process.argv.slice(2);
export const exePath = () => fileURLToPath(import.meta.url);
export const stdout = text => () => console.log(text);
export const stderr = text => () => console.error(text);
export const exitStatus = status => () => { process.exitCode = status; };
export const cleanExit = () => false;

const decoder = new TextDecoder('utf-8', { fatal: true, ignoreBOM: true });
export const readText = file => () => {
  try { return { text: decoder.decode(fs.readFileSync(file)), error: '' }; }
  catch (error) { return { text: '', error: error.message }; }
};
export const readDir = dir => () => {
  try {
    const items = fs.readdirSync(dir, { withFileTypes: true });
    const names = [];
    const kinds = [];
    for (const item of items) {
      names.push(item.name);
      kinds.push(item.isSymbolicLink() ? 3 : item.isFile() ? 1 : item.isDirectory() ? 2 : 3);
    }
    return { status: 0, names, kinds };
  } catch (error) {
    const code = error && error.code;
    return { status: code === 'ENOENT' || code === 'ENOTDIR' ? 1 : 2, names: [], kinds: [] };
  }
};
export const writeText = file => text => () => {
  try {
    fs.mkdirSync(path.dirname(file), { recursive: true });
    fs.writeFileSync(file, text);
    return '';
  } catch (error) { return error.message; }
};
export const fileExists = file => () => {
  try { return fs.statSync(file).isFile(); }
  catch { return false; }
};
export const canonical = file => () => {
  try { return fs.realpathSync.native(file); }
  catch { return file; }
};
export const relativeTo = file => name =>
  path.isAbsolute(name) ? name : path.join(path.dirname(file), name);

function outside(relative) {
  return relative === '..' || relative.startsWith('..' + path.sep) || path.isAbsolute(relative);
}
export const commonDir = files => {
  if (!files.length) return '';
  let root = path.dirname(files[0]);
  for (const file of files) {
    while (outside(path.relative(root, file))) {
      const parent = path.dirname(root);
      if (parent === root) return '';
      root = parent;
    }
  }
  return root === '.' ? '' : root;
};
export const outputPath = root => dir => file => extension => {
  const relative = dir ? path.relative(root, file) : file;
  if (dir && outside(relative)) return '';
  const out = dir ? path.join(dir, relative) : relative;
  return out.slice(0, out.length - path.extname(out).length) + '.' + extension;
};
