import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-async-context-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--skipLibCheck', '--moduleDetection', 'force', '--noEmit'];
function verify(source, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
}

try {
  verify(`interface Row { name: string; tag: "ok" | "none" }
async function read<T extends Row>(row: T): Promise<T["name"]> { return row.name; }
async function resolve<T extends Row>(row: T): Promise<T["name"]> { return Promise.resolve(row.name); }
async function explicit<T extends Row>(row: T): Promise<T["name"]> {
  return Promise.resolve<T["name"]>(row.name);
}
async function literal<T extends Row>(row: T): Promise<T["tag"]> { return Promise.resolve(row.tag); }
async function generic<T extends Row, K extends keyof T>(row: T, key: K): Promise<T[K]> {
  return Promise.resolve<T[K]>(row[key]);
}`);

  verify(`function wrong<T extends { id: string }>(): T["id"] { return 1; }
async function invalid<T extends { tag: "ok" }>(): Promise<T["tag"]> { return "other"; }
function generic<T extends { id: string }, K extends keyof T>(): T[K] { return "bad"; }
function mixed<T extends { a: string; b: number }>(): T["a" | "b"] { return "bad"; }
function signature<T extends { [key: string]: string }>(x:T): T["x"] { return x.x; }`, [2322, 2322, 2322, 2322, 2322]);

  verify(`function literal<T extends { tag: "ok" | "no" }>(): T["tag"] { return "ok"; }
function tuple<T extends readonly [string, number]>(): T[1] { return 1; }
function array<T extends number[]>(): T[0] { return 1; }
function numeric<T extends { [key: number]: string }>(): T[1] { return "ok"; }
function direct<T extends { name: string }, K extends "name">(row: T): T[K] { return row.name; }`);

  verify(`function mismatch<T extends unknown[]>(x: [...T, number], y: [...T, number, number]) {
  x = y;
}
function repeated<T extends unknown[]>(x: [...T, ...T], y: [...T, number]) {
  x = y;
}`, [2322, 2322]);

  verify(`class Base {
  async viaMethod(): Promise<this> { return this; }
  viaField = async (): Promise<this> => this;
  async viaPromise(): Promise<this> { return Promise.resolve(this); }
  async invalid(): Promise<this> { return new Base(); }
}
class Derived extends Base { extra = true; }
async function consume(value: Derived) {
  const x = await value.viaField();
  const y = await value.viaMethod();
  x.extra;
  y.extra;
}`, [2322]);

  verify(`declare function sync<Y, R, N>(callback: () => Generator<Y, R, N>): void;
sync<0, 0, 1>(function* () { const next = yield 0; return 0; });
declare function either<Y, R, N>(callback: () => Generator<Y, R, N> | AsyncGenerator<Y, R, N>): void;
either<0, 0, 1>(async function* () { const next = yield 0; return 0; });`);

  verify(`declare function run(gen: () => Generator<0, 0, 1>): void;
run(function* () { const ok: 1 = yield 0; return 0; });
run(function* () { const bad: 2 = yield 0; return 0; });
run(function* () { yield 1; return 0; });
run(function* () { yield 0; return 1; });`, [2345, 2322, 2345, 2345]);

  verify(`declare function run(gen: () => AsyncGenerator<"a" | "b", 0, number>): void;
run(async function* () { const n: number = yield "a"; return 0; });
run(async function* () { const n: number = yield "x"; return 0; });
run(async function* () { const n: number = yield "a"; return 1; });`, [2345, 2345]);

  verify(`function* e(): Generator<number, string, boolean> { yield "x"; return 1; }
async function* a(): AsyncGenerator<number, string, boolean> { yield "x"; return 1; }`, [2322, 2322, 2322, 2322]);

  verify(`function* gen(): Generator<string, number, any | undefined> {
  const selection: string = yield "a";
  return 1;
}
enum Direction { Back, Forward }
namespace Direction {
  export function is<T>(value: T | Direction): value is Direction {
    return typeof value === "number" && Direction[value] != null;
  }
}
const reverse: string = Direction[0];
const wrong: number = Direction[1];
const plain = { Back: Direction.Back, Forward: Direction.Forward, is: Direction.is };
plain[0];`, [2322, 7053]);

  verify(`declare function consume(g: () => Generator<(s: string) => number, { a: string }, boolean>): void;
consume(function* () { const b: boolean = yield s => s.length; return { a: "x", b: 4 }; });
consume(function* () { yield s => s.length; return { a: true }; });`, [2345]);

  verify(`declare function use(callback: () => Generator<string, number, any | undefined>): void;
use(function* () { const value: string = yield "x"; return 1; });
use(function* () { const value = yield "x"; return 1; });`);

  console.log('Async returns, generator contexts and constrained projections passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
