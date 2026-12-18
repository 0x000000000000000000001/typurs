import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-intersection-flow-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext'];
const run = (path, file, args = ['--noEmit']) => check({ path, args: [...flags, ...args] }, cwd, file).result;
const put = (file, text) => writeFileSync(join(cwd, file), text);
const ok = { status: 0, diagnostics: [] };

function verify(source, codes = []) {
  put('use.ts', source);
  const actual = run(cli, 'use.ts');
  if (reference) assert.deepEqual(actual, run(reference, 'use.ts'), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

const variants = `type NameKey = "name";
type Entry = { tag: NameKey, name: string } | { tag: "age", age: number };
type Select<K> = Entry & { tag: K };
declare const narrowed: Select<NameKey>;
declare const numeric: ({ tag: 1; text: string } | {tag: 2; code: number}) & {tag: 2};
declare const overlap: ({ tag: "a" | "x", text:string } | {tag: "b" | "x", code: number}) & {tag: "x"};`;

const alternatives = `interface Fields { left?: { name: string }; right?: { count: number }; }
type Sides = { left: object; right: undefined } | { left: undefined; right: object };
declare const item: Fields & Sides;
declare const hidden: { left: undefined } & Fields;`;

try {
  verify(`${variants}
const text: string = narrowed.name;
declare const reverse: { tag: "age" } & Entry;
const num: number = reverse.age;
declare const impossible: Select<"other">;
const empty: never = impossible;
const code: number = numeric.code;
const key: "x" = overlap.tag;`);

  // A shared tag can still select several arms. Access must succeed on each.
  verify(`${variants}
narrowed.age;
const incompatible: number = narrowed.name;
declare const ambiguous: Select<"age" | "name">;
ambiguous.name;
numeric.text;
overlap.text;`, [2339, 2322, 2339, 2339, 2339]);

  // Narrow the whole row on a property which is optional in just one factor.
  verify(`${alternatives}
if (item.left !== undefined) {
  const name: string = item.left.name;
  const absent: undefined = item.right;
} else {
  const count: number = item.right.count;
  const absent: undefined = item.left;
}`);
  verify(`${alternatives}
hidden.left.name;
const wrong: string = hidden.left;`, [18048, 2322]);

  // Named object arms also admit undefined without expanding the name.
  const named = `interface TreeNode { value: string; next?: TreeNode }
interface Tree { left?: TreeNode; right?: TreeNode }
type Side = { left: object; right: undefined } | { left: undefined; right: object };
declare const tree: Side & Tree;`;
  verify(`${named}
if (tree.left !== undefined) {
  const absent: undefined = tree.right;
  const text: string = tree.left.value;
} else {
  const text: string = tree.right.value;
}`);
  verify(`${named}
if (tree.left !== undefined) {
  tree.right.value;
} else {
  tree.left.value;
}`, [18048, 18048]);

  put('api.ts', `${alternatives}
export const left = item.left;
export const absent = hidden.left;
export function getCount() {
  if (item.left !== undefined) return 0;
  return item.right.count;
}`);
  const emit = dir => ['--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', dir];
  assert.deepEqual(run(cli, 'api.ts', emit('out')), ok);
  const output = readFileSync(join(cwd, 'out/api.d.ts'), 'utf8');
  assert.match(output, /const absent: undefined;/);
  assert.match(output, /function getCount\(\): number;/);
  if (reference) {
    assert.deepEqual(run(reference, 'api.ts', emit('ref')), ok);
    put('consumer.ts', `import * as actual from './out/api';
import * as expected from './ref/api';
const a: typeof expected = actual;
const b: typeof actual = expected;`);
    assert.deepEqual(run(reference, 'consumer.ts'), ok);
  }
  console.log('intersection narrowing and property declarations passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
