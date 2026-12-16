// Read the pinned Git objects directly to exclude local edits.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { checkout, revision } from './reference.mjs';

export const enumTree = 'packages/typescript/src/enums';

export function enumSources() {
  const tree = revision + ':' + enumTree;
  const git = (...args) => execFileSync('git', ['--no-replace-objects', ...args], { cwd: checkout });
  const sources = git('ls-tree', '--name-only', '-z', tree).toString().split('\0')
    .filter(name => name.endsWith('.enum.ts')).sort();
  assert.equal(sources.length, 35, 'Unexpected enum fixture count for ' + revision);
  return new Map(sources.map(name => [name, git('cat-file', 'blob', tree + '/' + name)]));
}
