import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-qualified-types-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
const flags = ['--ignoreConfig', '--strict', '--pretty', 'false', '--module', 'esnext', '--target', 'esnext'];
function run(path, file, args, expected = []) {
  const { result } = check({ path, args: [...flags, ...args] }, cwd, file);
  assert.deepEqual(result.diagnostics.map(t => Number(t.split(' TS')[1])).sort(), expected.toSorted(), JSON.stringify(result));
  assert.equal(result.status, expected.length ? 2 : 0);
  return result;
}
try {
  // Several aliases of the same declaration must see the private Key
  // from its original file. A method's type parameter can shadow that key.
  put('lib.mts', `type Key = { tag: "local", n: number };
type Wrap<T> = { readonly value: T };
type After<T> = T extends Wrap<infer Key> ? Key : Key;
declare const token: unique symbol;
interface Store {
  [token]: Key;
  get current(): Key;
  set current(next: Key);
  get(): [string, Wrap<Key>, number];
  put(x: Key, a: string, y: Wrap<Key>): Key;
  pass<Key>(v: Key): Key;
}
declare const store: Store;
export { store, store as other, token, After, Wrap };`);
  put('bridge.mts', 'export * from "./lib.mjs";');
  put('read.mts', `import { store, other, token, After, Wrap } from "./bridge.mjs";
type Key = { tag: "other", n: string };
declare const external: Key;
const one: number = store.current.n;
const two: number = other[token].n;
const three: number = store.get()[1].value.n;
const four: Key = store.pass(external);
const five: After<Wrap<Key>> = external;
const six: After<boolean> = store.current;
store.current = store.put(other.current, "ok", store.get()[1]);
const bad1: string = store.current.n;
const bad2: string = other[token].n;
const bad3: string = store.get()[1].value.n;
const bad4: After<boolean> = external;
store.current = external;
store.put(external, "bad", store.get()[1]);
declare const original: After<boolean>;
const wrong: Key = original;
const otherBranch: After<Wrap<Key>> = original;
const privateResult: After<Wrap<Key>> = store.current;
const accepted: Key = external;
const wrongAgain: After<Wrap<boolean>> = store.current;`);
  const verify = path => run(path, 'read.mts', ['--noEmit'], [2322, 2322, 2322, 2719, 2719, 2345, 2719, 2719, 2719, 2322]);
  const actual = verify(cli);
  if (reference) assert.deepEqual(actual, verify(reference));

  // The diagnostic must name the inferred default, even if the
  // conditional discovers it through an indexed access.
  put('defaults.mts', `interface Entry<A = number> { tag: "value" }
type Read<T> = T extends Entry<infer U> ? U : never;
declare const projected: Read<{y: Entry}["y"]>;
const rejected: boolean = projected;`);
  for (const compiler of [cli, reference].filter(Boolean)) {
    const run = spawnSync(compiler, [...flags, '--noEmit', 'defaults.mts'], { cwd, encoding: 'utf8' });
    assert.ifError(run.error);
    assert.equal(run.status, 2);
    assert.equal((run.stdout + run.stderr).trim(),
      "defaults.mts(4,7): error TS2322: Type 'number' is not assignable to type 'boolean'.");
  }

  // Vary the position of an open type in an otherwise closed argument
  // list. The use site can also have a private alias of the same name.
  for (const index of [0, 3, 7]) {
    const slots = Array.from({ length: 8 }, (_, i) => 'T' + i);
    const args = slots.map((_, i) => i === index ? 'Secret' : 'number');
    put('nested.mts', `type Secret = { value: string };
export type Row<${slots.join(', ')}> = readonly [${slots.join(', ')}];
export declare function read(): Row<${args.join(', ')}>;`);
    put('consumer.mts', `import { read } from "./nested.mjs";
type Secret = { value: number };
const valid: string = read()[${index}].value;
const bad: number = read()[${index}].value;
const adjacent: number = read()[${(index + 1) % slots.length}];`);
    const checkRow = path => run(path, 'consumer.mts', ['--noEmit'], [2322]);
    const result = checkRow(cli);
    if (reference) assert.deepEqual(result, checkRow(reference));
  }
  console.log('Private type names, generic shadowing and qualified export signatures passed');
} finally { rmSync(cwd, { force: true, recursive: true }); }
