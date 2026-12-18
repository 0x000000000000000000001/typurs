import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-indexed-constraints-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit'];
function verify(source, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  verify(`declare function read<O, K extends keyof O>(obj: O, key: K): O[K];
function fields<T extends { tag: string }, U extends T>(obj: U, value: T["tag"]) {
  const prop: keyof U = 'tag';
  const direct: string = value;
  const indirect: string = read(obj, 'tag');
}
function selected<V, T extends { a: V, b: V }, K extends 'a' | 'b'>(value: T[K]): V {
  return value;
}
function maybe<T extends { name?: string }>(x: T['name']): string | undefined { return x; }
function pass<T extends { x: string }, K extends keyof T>(key: K): keyof T { return key; }`);

  verify(`declare function read<O, K extends keyof O>(obj: O, key: K): O[K];
function invalid<T extends { tag: string }, K extends keyof T>(obj: T, x: T[K]) {
  const wrong: number = read(obj, "tag");
  const typo: keyof T = "other";
  read(obj, "other");
  x = "bad";
}
function wide<T extends { a: string }>(x: T[keyof T]): string { return x; }
function required<T extends { name?: string }>(x: T['name']): string { return x; }`,
  [2322, 2322, 2345, 2322, 2322, 2322]);

  verify(`declare function recover<Row, Key extends keyof Row>(input: Row[Key]): [Row, Key];
function invert<R, K extends keyof R>(v: R[K]): [R, K] { return recover(v); }
function flip<R, K extends keyof R>(v: R[K]): [K, R] { return recover(v); }`, [2322]);

  verify(`type Blend<U> = U & { extra: number };
type Valid<T, K extends keyof T> = (T & { extra: number })[K];
type Bad<T, U, K extends keyof T> = Blend<U>[K];
type Row = { a: string; b: number };
type Choice<T> = Row[T extends boolean ? "a" : "b"];
type Wrong<T> = Row[T extends boolean ? "x" : "b"];`, [2536, 2536]);

  verify(`interface A { x: string; y: number }
interface B { x: string; z: boolean }
type Shape = { x: unknown };
type ViaPick<T extends Shape> = Pick<T, 'x'>;
type ViaMap<T extends Shape> = { [K in 'x']: T[K] };
type ViaObject<T extends Shape> = { x: T['x'] };
type Value<T extends Shape> = T['x'];
declare const a: ViaPick<A>, b: ViaMap<A>, c: ViaObject<A>, d: Value<A>;
const a2: ViaPick<B> = a;
const b2: ViaMap<B> = b;
const c2: ViaObject<B> = c;
const d2: Value<B> = d;
const cross: ViaObject<B> = a;
const picked: Pick<B, 'x'> = a;`, [2322, 2322, 2322]);

  verify(`interface Options { width?: number; height?: number }
type Copy<V extends string[]> = { [K in keyof V]: V[K] };
declare function collect<T extends Record<string, string[]>>(obj: {
  [K in keyof T & keyof Options]: { values: Copy<T[K]> }
}): T;
declare function simple<T extends Record<string, string[]>>(obj: {
  [K in keyof Options & keyof T]: { values: T[K] }
}): T;
const a = collect({ width: { values: ["x", "y"] } });
const b = simple({ height: { values: ["x", "y"] } });
const exact: ["x", "y"] = a.width;
const wrongNumber: [number, number] = a.width;
const wrongSize: [string] = a.width;
const broad: number = b.height;
const bad = collect({ width: { values: [0] } });`, [2322, 2322, 2322, 2322]);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
