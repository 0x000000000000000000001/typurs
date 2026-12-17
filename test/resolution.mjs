import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-resolution-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);
const args = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--moduleDetection', 'force', '--pretty', 'false'];

function run(bin, files, flags, status, env = {}) {
  const cmd = spawnSync(bin, [...args, ...flags, ...files], {
    cwd, env: { ...process.env, ...env, TYPURS_TRACE_JOBS: '1' }, encoding: 'utf8', timeout: 15000,
  });
  assert.ifError(cmd.error);
  const output = cmd.stdout + cmd.stderr;
  assert.equal(cmd.status, status, output);
  if (bin === cli && env.TYPURS_JOBS === '4') {
    // Error batches retry serially. The successful emit must exercise
    // independent worker caches, even if a fallback would emit the same bytes.
    const trace = status ? 'typurs: retrying serially\n' : 'typurs: merged 4 workers\n';
    assert.ok(cmd.stderr.startsWith(trace), output);
    return cmd.stdout + cmd.stderr.slice(trace.length);
  }
  return output;
}
const settings = [
  { TYPURS_JOBS: '1', TYPURS_RESOLUTION_CACHE: '0' },
  { TYPURS_JOBS: '1', TYPURS_RESOLUTION_CACHE: '1' },
  { TYPURS_JOBS: '4', TYPURS_RESOLUTION_CACHE: '1' },
];
const locations = text => [...text.matchAll(/([\w.-]+\(\d+,\d+\)): error (TS\d+):/g)]
  .map(([, pos, code]) => pos + ' ' + code).sort();

try {
  put('code.ts', `type Lens<T, K extends keyof T> = T[K];
type Translate<T> = T extends number ? { value: "n" } : { value: "s" };
type Pair<T> = { left: T; right: T };
type Keys<T> = { readonly [K in keyof T]: Pair<T[K]> };
interface NodeData { id: number; label: string }
declare const entry: Keys<NodeData>;
declare const tail: Translate<Lens<NodeData, "id">>;
const first: number = entry.id.left;
const second: string = entry.label.right;
const prefix: "n" = tail.value;
function strings() {
  type Local = Keys<{ key: string }>;
  const v: Local = { key: { left: "a", right: "b" } };
  const yes: string = v.key.left;
  const no: boolean = v.key.right;
}
function numbers() {
  type Local = Keys<{ key: number }>;
  const v: Local = { key: { left: 3, right: 4 } };
  const yes: number = v.key.right;
  const no: string = v.key.left;
}
const fail1: string = entry.id.right;
const fail2: number = entry.label.left;
const fail3: "s" = tail.value;
entry.id = { left: 0, right: 1 };`);
  put('flow.ts', `type Result<T> = T extends { kind: "ok" } ? number : string;
type Box<T> = { result: Result<T> };
interface Flag { kind: "ok" }
interface Err { kind: "err" }
declare const a: Box<Flag>;
declare const b: Box<Err>;
let choice: Box<Flag> | Box<Err> = a;
const ok: number = choice.result;
choice = b;
const nope: number = choice.result;
choice = a;
const again: string = choice.result;
const other: string = b.result;`);
  const files = ['code.ts', 'flow.ts'];
  // Exercise several independent instantiations and force eviction.
  for (let i = 0; i < 12; i++) {
    const file = 'row' + i + '.ts';
    const value = i % 2 ? 'number' : 'boolean';
    put(file, `type Row<T> = { readonly [P in keyof T]: T[P] };
interface Data { payload: ${value}; next?: Data }
declare const record: Row<Data>;
export const payload = record.payload;
export const next = record.next?.payload;
export const again = record.payload;
`);
    files.push(file);
  }

  const reports = settings.map(env => run(cli, files, ['--noEmit'], 2, env));
  for (const text of reports) assert.equal(text, reports[0]);
  const diagnostics = locations(reports[0]);
  assert.equal(diagnostics.length, 8);
  assert.equal(diagnostics.filter(x => x.endsWith('TS2322')).length, 7);
  assert.equal(diagnostics.filter(x => x.endsWith('TS2540')).length, 1);
  if (reference) assert.deepEqual(diagnostics, locations(run(reference, files, ['--noEmit'], 2)));

  const trees = settings.map((env, i) => {
    const dir = 'emit' + i;
    run(cli, files.slice(2), ['--declaration', '--sourceMap', '--outDir', dir], 0, env);
    const read = name => readFileSync(join(cwd, dir, name), 'utf8');
    const names = readdirSync(join(cwd, dir)).sort();
    assert.equal(names.length, 36);
    return names.map(name => [name, read(name)]);
  });
  for (const tree of trees) assert.deepEqual(tree, trees[0]);
  console.log('Type resolution preserves diagnostics, JavaScript, declarations and maps across scopes and workers');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
