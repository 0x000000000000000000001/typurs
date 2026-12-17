import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-relations-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false', '--skipLibCheck'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

function check(source, codes) {
  put('case.mts', source);
  const args = ['--noEmit', 'case.mts'];
  const status = codes.length ? 2 : 0;
  const found = run(cli, args, status);
  assert.deepEqual(found.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(found, run(reference, args, status), source);
}

try {
  check(`interface IntLike {
  normalize(): this;
  readonly value: number;
}
type Wrapped<T> = (T extends number ? IntLike : { value: string }) & { tag: T };
function preserve(x: Wrapped<1>) {
  const shape: { normalize(): { tag: 1 } } = x;
  return shape.normalize().tag;
}
type Get<T> = T extends { readonly ok: true; content: infer U } ? U : never;
type Token = Get<{ ok: true; content: "set" } | { ok: false; content: "unset" }>;
const token: Token = "set";
interface Variants {
  invoke(s: string): string;
  invoke(n: number): number;
}
declare const variants: Variants;
const numberFn: { invoke(n: number): number } = variants;
const textFn: { invoke(s: string): string } = variants;
`, []);

  check(`type Flag<T> = ("ok" | "off" | undefined) & (T extends number ? "ok" | undefined : "off");
type Mirror<T> = (T extends number ? "off" : "ok") & Flag<string>;
declare const on: Flag<number>, off: Flag<string>, mixed: Flag<number | string>;
const invalid: "ok" = on;
const active: "off" = off;
const wrong: "ok" = off;
const fail: "ok" = mixed;
declare const together: Mirror<1>;
const same: "off" = together;
const err: "ok" = together;
`, [2322, 2322, 2322, 2322]);

  check(`interface Fluent {
  self(): this;
  clone: () => this;
  readonly id: number;
}
type Branded<T> = (T extends number ? Fluent : { id: string }) & { extra: boolean };
declare const value: Branded<number>;
declare const other: Branded<"no">;
const ok: { self(): { extra: boolean } } = value;
const bad: { self(): { extra: string } } = value;
const good: { clone: () => { extra: boolean } } = value;
const err: { clone: () => { extra: number } } = value;
const mismatch: { id: number } = other;
`, [2322, 2322, 2322]);

  check(`declare const first: unique symbol, second: unique symbol;
type Data = { label: "ready"; [first]: number } & { active: boolean; [second]: string };
declare const row: Data;
const good: { [second]: string } = row;
const bad: { [first]: string } = row;
const wrong: { [second]: number } = row;
type Conflict = Data & { label: "invalid" };
declare const impossible: Conflict;
const neverValue: never = impossible;
interface ReadWrite {
  get value(): number;
  set value(v: number | string);
}
declare const source: { id: number } & ReadWrite;
const ok: { value: number } = source;
const err: { value: string } = source;
`, [2322, 2322, 2322]);

  check(`interface Result<T> {
  status: "done";
  version: number;
  payload: T;
}
type Data<T> = T extends Result<infer U> ? U : null;
declare const ok: Data<{ status: "done"; version: 1; payload: string }>;
declare const no: Data<{ status: "other"; version: 1; payload: string }>;
declare const missing: Data<{ status: "done"; payload: number }>;
const value: string = ok;
const absent: null = no;
const other: null = missing;
const bad: number = ok;
const err: string = no;
const invalid: number = missing;
`, [2322, 2322, 2322]);

  check(`type Rest<T> = T extends { tag: "ok"; parts: readonly [unknown, ...infer Tail] } ? Tail : never;
type Piece<T> = T extends { field: \`key-\${infer P}\` } ? P : never;
type Callback<T> = T extends { use: (x: infer A) => infer B } ? [A, B] : never;
type Box<T> = { content: T };
type HasArray<T> = T extends { items: Box<readonly (infer Item)[]> } ? Item : null;
declare const rest: Rest<{ tag: "ok"; parts: [1, string, number] }>;
declare const piece: Piece<{ field: "key-suffix" }>;
declare const result: Callback<{ use: (x: number) => string }>;
declare const item: HasArray<{ items: Box<string[]> }>;
const valid: [string, number] = rest;
const wrong: [number, string] = rest;
const ok: "suffix" = piece;
const err: "key" = piece;
const args: [number, string] = result;
const bad: [string, string] = result;
const good: string = item;
const mismatch: number = item;
`, [2322, 2322, 2322, 2322]);

  check(`type Token = { key: number };
type Wrap<Token> = Token & { id: string };
type Id<T> = T;
type Reference<T> = { value: T; chain: Reference<T>[] };
type Links<T> = Id<Reference<T>> & { id: T };
declare const refs: Links<number>;
const first: number = refs.chain[0].value;
declare const row: Wrap<Id<Id<{ key: string }>>>;
const key: string = row.key;
const invalid: number = row.key;
const good: { key: string } = row;
const bad: Token = row;
type Cyclic = string | Cyclic;
`, [2322, 2322, 2456]);

  console.log('Structural comparison, receiver binding, conditional inference and alias cycles verified');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
