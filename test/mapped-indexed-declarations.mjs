import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-mapped-index-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
function run(path, file, args) {
  const options = ['--ignoreConfig', '--pretty', 'false', '--strict',
    '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'legacy', ...args];
  const { result } = check({ path, args: options }, cwd, file);
  assert.deepEqual(result, { status: 0, diagnostics: [] });
}
try {
  put('source.ts', `type Frozen<Item> = { readonly [K in keyof Item]: Item[K] };
type PartialBox<Item> = { [K in keyof Item]?: { value: Item[K] } };
export declare function freeze<A extends unknown[]>(...args: A): Frozen<A[number]>;
export declare function box<A extends unknown[]>(...args: A): PartialBox<A[0]>;
export declare function direct<A>(a: A): Frozen<A>;`);
  put('api.ts', `import { freeze, box, direct } from "./source";
export const choose = <Item extends unknown[]>(...args: Item) => freeze(...args);
export const first = <K extends unknown[]>(...args: K) => box(...args);
export const all = <A>(a: A) => direct(a);
type Keyed<T> = { [K in keyof T]: T[K] & { key?: string } };
type Cached<T> = { [K in keyof T]: T[K] & { ttl?: number } };
export const register = <T>(entries: Keyed<T> & Cached<T>) => {
  Object.keys(entries).forEach(name => {
    const { key, ttl } = entries[name as keyof T];
  });
};`);
  const emit = dir => ['--declaration', '--emitDeclarationOnly', '--rootDir', '.', '--outDir', dir];
  run(cli, 'api.ts', emit('out'));
  const api = readFileSync(join(cwd, 'out/api.d.ts'), 'utf8');
  assert.equal((api.match(/extends infer /g) ?? []).length, 2);
  assert.doesNotMatch(api, /#|\bany\b/);
  if (reference) {
    run(reference, 'api.ts', emit('reference'));
    // Concrete calls alone cannot detect incompatible deferred return types.
    put('use.ts', `import * as actual from "./out/api";
import * as expected from "./reference/api";
const left: typeof expected = actual;
const right: typeof actual = expected;
const result = actual.choose({ a: 1 }, { b: "two" });
const union: {a: number} | {b: string} = result;
// @ts-expect-error a single key cannot be assumed on a union
result.a;
const item = actual.choose({ key: 1 });
// @ts-expect-error the map preserves its readonly modifier
item.key = 2;
const first = actual.first({ count: 1 }, { name: "two" });
const count: number | undefined = first.count?.value;
// @ts-expect-error the projection uses only the first input
first.name;
type Jobs = { read: { enabled: boolean } };
const done: void = actual.register<Jobs>({ read: { enabled: true, key: "json", ttl: 3 } });
// @ts-expect-error key comes from the first mapping
actual.register<Jobs>({ read: { enabled: true, key: 1 } });
// @ts-expect-error ttl comes from the second mapping
actual.register<Jobs>({ read: { enabled: true, ttl: "daily" } });
// @ts-expect-error the input type is still required
actual.register<Jobs>({ read: { ttl: 1 } });`);
    run(reference, 'use.ts', ['--noEmit']);
  }
  console.log('Private mapped projections retain generic compatibility.');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
