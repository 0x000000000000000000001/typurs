import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-union-any-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force'];

function verify(source, codes = [], emit = false) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = (path, dir) => {
    const args = emit ? ['--declaration', '--emitDeclarationOnly', '--outDir', dir] : ['--noEmit'];
    return check({ path, args: [...flags, ...args] }, cwd, 'use.ts').result;
  };
  const actual = run(cli, 'out');
  if (reference) assert.deepEqual(actual, run(reference, 'ref'), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  // The any constituent can be separated from an access by several aliases.
  verify(`type Loose = any;
type Forward = Loose;
interface Entry { name: string; size: number }
type Maybe = Entry | Forward;
type Result<T> = T | Entry;
declare const nested: Result<Loose> | null;
nested["extra"];
nested.extra;
declare const record: Maybe;
const size: string = record.size;
record.missing;
record["anything"];
function read<K extends PropertyKey>(s: Forward | Entry, k: K) { const result: boolean = s[k]; }
function readNullable<K extends keyof any>(s: Forward | null, k: K) { const result: boolean = s[k]; }
export const flexible = record.size;
export const indexed = record["anything"];`, [], true);
  const declaration = dir => readFileSync(join(cwd, dir, 'use.d.ts'), 'utf8').trim();
  assert.match(declaration('out'), /const flexible: any;/);
  assert.match(declaration('out'), /const indexed: any;/);
  if (reference) assert.equal(declaration('out'), declaration('ref'));

  // A guard can leave the unresolved name beside an indexed projection.
  // Report its missing declarations without cascading index diagnostics.
  verify(`declare function select<K extends keyof UnresolvedMap, U extends UnresolvedMap[K]>(value: MissingBase | null, kind: K): value is U;
function read<K extends keyof UnresolvedMap, P extends keyof UnresolvedMap[K]>(value: MissingBase | null, kind: K, prop: P) {
  if (select(value, kind)) value[prop];
}`, Array(6).fill(2304));

  // Ordinary unions still require a property on every member.
  verify(`interface Entry { name: string; size: number }
interface Alternative { label: string; size: number }
declare const record: Entry | Alternative;
const size: string = record.size;
record.name;
record["missing"];
function read(s: Entry | Alternative, key: string) { return s[key]; }
function nullable(s: Entry | null) { return s["size"]; }`, [2322, 2339, 7053, 7053, 18047]);
  console.log('Checked member and indexed accesses through aliases of any');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
