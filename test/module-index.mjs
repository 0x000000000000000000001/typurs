import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-module-index-'));
const put = (name, body) => writeFileSync(join(cwd, name), body);
function run(bin, args, expected = []) {
  const cmd = ['--ignoreConfig', '--module', 'esnext', '--pretty', 'false', ...args];
  const proc = spawnSync(bin, cmd, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  const diagnostics = [...output.matchAll(/\(\d+,\d+\): error TS(\d+):/g)];
  assert.deepEqual(diagnostics.map(m => Number(m[1])), expected, output);
  assert.equal(proc.status === 0, !expected.length, output);
  return diagnostics.map(m => m[0]);
}
function check(file, codes = []) {
  const args = ['--noEmit', file];
  const positions = run(cli, args, codes);
  if (reference) assert.deepEqual(positions, run(reference, args, codes), file);
}

try {
  // Exercise sparse and dense lookups. The input, public and imported names
  // have different orders. Several names are both a type and a value.
  for (const width of [2, 127]) {
    const ids = Array.from({ length: width }, (_, i) => 'x' + i);
    put('local.mts', [
      ...ids.map((id, i) => 'const ' + id + ' = ' + (i + 1) + ';'),
      'type Dual = { n: number };',
      'const Dual = 42;',
      'class Pair { n: number = 2; }',
      'function pick(d: Dual):number { return d.n; }',
      'export { ' + ids.join(', ') + ', Dual, Pair, pick };',
    ].join('\n'));
    const aliases = ids.map(id => id + ' as public' + id).reverse();
    put('api.mts', 'export { ' + aliases.join(', ') + ', Dual as Shared, Pair, pick as choose } from "./local.mjs";');
    const imports = ids.map(id => 'public' + id + ' as ' + id);
    const use = [
      'import { ' + imports.join(', ') + ', Shared, Pair, type choose } from "./api.mjs";',
      'const obj:Shared = { n: Shared };',
      'const p:Pair = new Pair();',
      'const n:ReturnType<typeof choose> = p.n;',
      'export const total = obj.n + x0 + x' + (width - 1) + ';',
    ].join('\n');
    put('use.mts', use);
    check('use.mts');
    const out = 'output' + width;
    run(cli, ['--outDir', out, 'use.mts']);
    const js = join(cwd, out, 'use.mjs');
    assert.doesNotMatch(readFileSync(js, 'utf8'), /choose/);
    assert.equal((await import(pathToFileURL(js))).total, 43 + width);
    put('use.mts', use + '\nconst a:string = Shared;\nconst b:Shared = {n:"oops"};\nchoose(obj);');
    check('use.mts', [2322, 2322, 1361]);
    put('use.mts', use + '\nexport { missingA, missingB };');
    check('use.mts', [2304, 2304]);
  }
  // A barrel can shadow a global used by an imported generic. Only its
  // own declarations should resolve Array to the barrel's private alias.
  put('source.mts', `export type Model<T> = { values: Array<T> };
export function pack<T>(items: Array<T>): Array<T> { return items; }`);
  put('middle.mts', `import type { Model, pack as imported } from "./source.mjs";
type Array<T> = { unrelated: T };
export type Box = Model<number>;
export type Packer = typeof imported;
export type Own = Array<boolean>;
export { pack } from "./source.mjs";`);
  const valid = `import { type Box, type Packer, type Own, pack } from "./middle.mjs";
declare const b: Box;
declare const f: Packer;
declare const custom: Own;
const local: boolean = custom.unrelated;
const direct: number[] = b.values;
const forwarded: number[] = pack([1]);
const queried: number[] = f([1]);`;
  put('use.mts', valid);
  check('use.mts');
  put('use.mts', valid + `
const wrongBox: string[] = b.values;
const wrongPack: string[] = pack([1]);
const wrongQuery: string[] = f([1]);
const wrongLocal: number = custom.unrelated;`);
  check('use.mts', [2322, 2322, 2322, 2322]);

  // Private class identity survives named and namespace import paths.
  put('token.mts', 'export class Token { private id: number = 1; }');
  put('named.mts', 'import { Token } from "./token.mjs"; export type A = { x: Token };');
  put('space.mts', 'import type * as lib from "./token.mjs"; export type B = { x: lib.Token };');
  put('use.mts', `import type { A } from "./named.mjs";
import type { B } from "./space.mjs";
declare const a: A;
const same: B = a;
class Token { private id: number = 1; }
const wrong: Token = a.x;`);
  check('use.mts', [2322]);

  // Simple arguments are reusable. Private types in otherwise identical
  // signatures and local binders with the same spelling keep their scope.
  put('store.d.mts', `type Row = { id: string };
export interface Store {
  (rows: number[]): string;
  list(): Array<string>;
  map(cb: (a: Row) => string): string[];
  load(): Array<Row>;
  readonly view: readonly [number, Row];
  local<Row>(items: Array<Row>): Array<Row>;
  pin(value: NoInfer<Row>): Row;
}`);
  const store = `import type { Store } from "./store.mjs";
type Row = { id: boolean };
type NoInfer<T> = number;
declare const store: Store;
const text: string = store([1, 2]);
const names: readonly string[] = store.list();
const ids: string[] = store.map(row => row.id);
const value: string = store.load()[0].id;
const first: string = store.view[1].id;
const local: boolean = store.local([{ id: false }])[0].id;
const pinned: string = store.pin({ id: "valid" }).id;`;
  put('use.mts', store);
  check('use.mts');
  put('use.mts', store + '\nconst bad: boolean = store.load()[0].id;');
  check('use.mts', [2322]);

  // Distinct modules reuse every short name. The leaf can only be
  // resolved through each intervening module's private alias.
  for (const [depth, width] of [[2, 1], [29, 24]]) {
    const keys = Array.from({length: width}, (_, i) => 'T' + i);
    for (let i = 0; i < depth; ++i) {
      const imports = keys.map(k => k + ' as Prev' + k).join(', ');
      const edge = i ? 'import type {' + imports + '} from "./level' + (i - 1) + '.mjs";\n' : '';
      const types = keys.map((k, j) => 'export interface ' + k + ' { value: ' +
        ((i + j) % 2 ? 'number' : 'string') + '; ' + (i ? 'item: Prev' + k : '') + ' }');
      put('level' + i + '.d.mts', edge + types.join('\n'));
    }
    const last = keys.at(-1);
    const head = 'import type {' + last + ' as Root} from "./level' + (depth - 1) + '.mjs";\n' +
      'interface ' + last + ' { value: boolean }\ndeclare const obj: Root;\n';
    const path = 'obj' + '.item'.repeat(depth - 1) + '.value';
    const leaf = width % 2 ? 'string' : 'number';
    put('use.mts', head + 'const witness: ' + leaf + ' = ' + path + ';');
    check('use.mts');
    put('use.mts', head + 'const bad: boolean = ' + path + ';');
    check('use.mts', [2322]);
  }
  console.log('Module lookup order, aliases and type/value namespaces passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
