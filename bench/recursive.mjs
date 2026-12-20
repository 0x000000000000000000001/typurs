// Time the same diagnostic work across two native typurs builds.
// Keep the TypeScript oracle out of the timer. The upstream example
// still produces different diagnostics and cannot establish a speedup
// against the reference compiler.
import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir, cpus } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check, compilers, revision, verifyCheckout } from '../tools/reference.mjs';
import { cases } from '../tools/corpus-inputs.mjs';
import { sha256 } from './hash.mjs';
import { summary } from './stats.mjs';

export const recursiveFile = 'conformance/types/conditional/conditionalTypes2.ts';
export const recursiveArgs = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--pretty', 'false', '--noEmit'];
export const recursiveCases = ['branching', 'suffix', recursiveFile];
export function recursiveSource(name) {
  if (name === recursiveFile) return readFileSync(join(cases, name));
  if (name === 'suffix') return `type Args = [number, ...string[], boolean];
declare let a: Args;
declare let b: [number, string, string, boolean];
declare let c: [number, string, string, number];
declare let d: [number, number, string, boolean];
a = b;
a = c;
a = d;
`;
  assert.equal(name, 'branching');
  const declarations = ['interface Leaf<T> { value: T }'];
  let child = 'Leaf';
  for (let i = 0; i < 13; ++i) {
    declarations.push(`interface Packet${i}<T> { split(): [T, ${child}<T>, ${child}<T>] }`);
    child = 'Packet' + i;
  }
  return declarations.join('\n') + `
declare let left: ${child}<string>, right: ${child}<number>;
left = right; right = left;
`;
}

function runCase(name, binaries) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-recursive-'));
  const input = recursiveSource(name);
  const run = tool => check({ path: binaries[tool].path, args: recursiveArgs }, cwd, 'case.ts');
  try {
    writeFileSync(join(cwd, 'case.ts'), input);
    const expected = run('tsc').result;
    const actual = run('typurs').result;
    assert.equal(actual.status, 2);
    assert.ok(actual.diagnostics.length > 0);
    if (name !== recursiveFile) {
      assert.deepEqual(actual, expected);
      assert.deepEqual(run('before').result, actual);
    }
    const prior = name === recursiveFile ? run('before').result : actual;
    assert.equal(prior.status, 2);
    const resultsByTool = { before: prior, typurs: actual };
    const samples = { before: [], typurs: [] };
    const order = Array.from({ length: 6 }, (_, index) =>
      index % 2 ? ['typurs', 'before'] : ['before', 'typurs']);
    for (const pair of order) for (const tool of pair) {
      const { result, ms } = run(tool);
      assert.deepEqual(result, resultsByTool[tool]);
      samples[tool].push(ms);
    }
    assert.equal(sha256(readFileSync(join(cwd, 'case.ts'))), sha256(input));
    return { name, input: sha256(input), expected, actual, order,
      before: summary(samples.before), typurs: summary(samples.typurs) };
  } finally { rmSync(cwd, { force: true, recursive: true }); }
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  assert.equal(process.argv.length, 3, 'Usage: node bench/recursive.mjs previous-binary');
  verifyCheckout();
  const tools = { ...compilers(), before: { path: resolve(process.argv[2]) } };
  const hashes = () => Object.fromEntries(Object.entries(tools).map(([k, v]) => [k, sha256(readFileSync(v.path))]));
  const binaries = hashes();
  assert.equal(new Set(Object.values(binaries)).size, 3);
  const runs = recursiveCases.map(name => runCase(name, tools));
  assert.deepEqual(hashes(), binaries);
  console.log(JSON.stringify({ revision, binaries, cpu: cpus()[0].model, args: recursiveArgs,
    rounds: 6, warmupRounds: 1, runs }, null, 2));
}
