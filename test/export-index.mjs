import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-export-index-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
const flags = ['--ignoreConfig', '--strict', '--pretty', 'false', '--module', 'esnext', '--target', 'esnext'];
function run(path, file, args, expected = []) {
  const { result } = check({ path, args: [...flags, ...args] }, cwd, file);
  assert.deepEqual(result.diagnostics.map(t => Number(t.split(' TS')[1])).sort(), expected.toSorted(), JSON.stringify(result));
  assert.equal(result.status, expected.length ? 2 : 0);
  return result;
}
try {
  // Exercise both index strategies in declaration order, with several
  // importers sharing the same module. Two declarations can share the
  // same spelling, and a class has separate value and type facets.
  for (const width of [1, 11, 12, 53]) {
    const ids = Array.from({ length: width }, (_, i) => width - i);
    put('lib.mts', [
      'export interface Slot { id: number }',
      ...ids.map(i => 'export const item' + i + ' = ' + i + ';'),
      'export const Slot: Slot = { id: 7 };',
      'export class Box { constructor(public n: number) {} }',
      'export default Box;',
    ].join('\n'));
    put('barrel.mts', 'export * from "./lib.mjs";\nexport { Slot as Entry } from "./lib.mjs";');
    put('left.mts', `import DefaultBox, { Slot, item1 } from "./lib.mjs";
const s: Slot = Slot;
export const left: DefaultBox = new DefaultBox(item1 + s.id);`);
    put('right.mts', `import { Box, item${width} as last } from "./lib.mjs";
import { Entry } from "./barrel.mjs";
const s: Entry = Entry;
export const right: Box = new Box(last + s.id);`);
    put('main.mts', `export { left } from "./left.mjs";
export { right } from "./right.mjs";`);
    const out = 'out' + width;
    run(cli, 'main.mts', ['--declaration', '--noEmitOnError', '--outDir', out]);
    if (reference) run(reference, 'main.mts', ['--noEmit']);
    const api = await import(pathToFileURL(join(cwd, out, 'main.mjs')));
    assert.equal(api.left.n, 8);
    assert.equal(api.right.n, width + 7);
    const dts = readFileSync(join(cwd, out, 'lib.d.mts'), 'utf8');
    assert.deepEqual([...dts.matchAll(/\bconst (item\d+)\b/g)].map(m => m[1]), ids.map(i => 'item' + i));
    put('consumer.mts', `import { left, right } from "./${out}/main.mjs";
const n: number = left.n + right.n;`);
    run(reference || cli, 'consumer.mts', ['--noEmit']);
    put('bad.mts', `import { Absent } from "./lib.mjs";
import { Absent as Other } from "./barrel.mjs";`);
    const bad = path => run(path, 'bad.mts', ['--noEmit'], [2614, 2305]);
    const actual = bad(cli);
    if (reference) assert.deepEqual(actual, bad(reference));
  }
  // Private names in a signature refer to its declaring module, even
  // when a consumer shadows them. Vary the first field that needs a name
  // from that scope and keep an independent generic method in between.
  for (const prefix of [0, 1, 24]) {
    const fixed = Array.from({ length: prefix }, (_, i) => `f${i}: { value: number };`);
    put('surface.ts', `type Key = { id: string };
export interface Api {
  ${fixed.join('\n  ')}
  get(): Key;
  id<Key>(arg: Key): Key;
  apply(f: (arg: Key) => string): string;
}
export declare const api: Api;`);
    put('use.ts', `import { api } from './surface.js';
type Key = { id: number };
const text: string = api.get().id;
const n: number = api.id(1);
const result: string = api.apply((k) => k.id);
const bad: number = api.get().id;
api.apply((k: Key) => 'wrong');`);
    const checkSurface = path => run(path, 'use.ts', ['--noEmit'], [2322, 2345]);
    const actual = checkSurface(cli);
    if (reference) assert.deepEqual(actual, checkSurface(reference));
  }
  // An index must not inherit object keys or normalize names that
  // have distinct spellings. Each private alias has a different type.
  const keys = ['__proto__', 'constructor', 'hasOwnProperty', 'toString', '𐐀', 'é', 'e\u0301'];
  const slots = keys.map((_, i) => 'v' + i);
  put('keys.mts', [
    ...Array.from({ length: 20 }, (_, i) => `type Pad${i} = number;`),
    ...keys.map((name, i) => `type ${name} = { value: ${i} };`),
    ...keys.map((name, i) => `export declare const ${slots[i]}: ${name};`),
  ].join('\n'));
  put('read.mts', [
    `import { ${slots.join(', ')} } from "./keys.mjs";`,
    ...slots.map((slot, i) => `const ok${i}: ${i} = ${slot}.value;`),
    ...slots.map((slot, i) => `const bad${i}: string = ${slot}.value;`),
  ].join('\n'));
  const checkKeys = path => run(path, 'read.mts', ['--noEmit'], keys.map(() => 2322));
  const result = checkKeys(cli);
  if (reference) assert.deepEqual(result, checkKeys(reference));
  console.log('Shared export lookups preserve declaration order, aliases and type/value facets');
} finally { rmSync(cwd, { force: true, recursive: true }); }
