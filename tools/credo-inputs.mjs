// Inputs shared by the full-project correctness, timing and RSS probes.
import { execFileSync } from 'node:child_process';
import { readFileSync, readdirSync } from 'node:fs';
import { join, relative } from 'node:path';
import { fileURLToPath } from 'node:url';
import { hashFiles, sha256 } from '../bench/hash.mjs';

export const cwd = fileURLToPath(new URL('../../purescript-credo/', import.meta.url));
export const args = ['--noEmit', '--project', 'tsconfig.json'];
export const sha = path => sha256(readFileSync(path));
const git = (...args) => execFileSync('git', args, { cwd, encoding: 'utf8' }).trim();

export function projectManifest() {
  const tracked = git('ls-files', '-z', '--', '*.ts').split('\0').filter(Boolean);
  return {
    head: git('rev-parse', 'HEAD'),
    clean: git('status', '--porcelain') === '',
    inputs: Object.fromEntries([...tracked, 'tsconfig.json', 'package.json', 'package-lock.json']
      .map(file => [file, sha(join(cwd, file))])),
  };
}

export function fingerprints(pair, sources) {
  const deps = readdirSync(join(cwd, 'node_modules'), { recursive: true, withFileTypes: true })
    .filter(f => f.isFile() && (f.name === 'package.json' || /\.[mc]?ts$/.test(f.name)))
    .map(f => relative(cwd, join(f.parentPath, f.name))).sort();
  return {
    binaries: Object.fromEntries(Object.entries(pair).map(([name, compiler]) => [name, sha(compiler.path)])),
    sources, dependencyFiles: deps.length, dependencySha256: hashFiles(cwd, deps),
  };
}
