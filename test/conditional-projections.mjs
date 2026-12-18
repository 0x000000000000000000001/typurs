import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-conditional-projections-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit'];

function verify(source, codes = []) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const run = path => check({ path, args }, cwd, 'case.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  const observed = actual.diagnostics.map(d => Number(d.split(' TS')[1]));
  assert.deepEqual(observed.toSorted(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  verify(`type Values<T> = T extends { [K in keyof T]: infer V } ? V : never;
type Entries<T> = T extends { [K in infer Keys]: infer V } ? [Keys, V] : never;
type Shape<T> = T extends keyof (infer U) ? U : never;
type Data = { label: string; count: number };
const text: Values<Data> = "ok";
const count: Values<Data> = 1;
const item: Entries<Data> = ["label", 42];
const shape: Shape<"id"> = { id: 1 };
const badValue: Values<Data> = false;
const badKey: Entries<Data> = ["other", 1];
const badItem: Entries<Data> = ["label", false];
const badShape: Shape<"id"> = { other: true };
const numeric: Shape<number> = {};
const numericKey: Shape<1> = { 1: "x" };`, [2322, 2322, 2322, 2353, 2322, 2322]);

  verify(`type Keys<T> = { [K in keyof T]: K } extends { [P in keyof T]: infer V } ? V : never;
type Subset<T> = { [K in keyof T]: string extends K ? never : K } extends { [P in keyof T]: infer V } ? V : never;
type Extra<T> = { [K in keyof T]: K | "bad" } extends { [P in keyof T]: infer V } ? V : never;
type PickSubset<T> = Pick<T, Subset<T>>;
type WrongDomain<T, U> = Pick<U, Keys<T>>;
type WrongValues<T> = Pick<T, Extra<T>>;
const key: Keys<{ a: string, b: number }> = "b";
const empty: Keys<{}> = "bad";
const indexed: Subset<{ [k: string]: string; label: string }> = "label";`, [2344, 2344, 2322, 2322]);

  // An ordinary string index is a single declaration. Explicit keys
  // with incompatible projected values prevent a shared inference.
  verify(`type Domain<T> = { [K in keyof T]: K } extends { [P in keyof T]: infer V } ? V : "miss";
type Selected<T> = { [K in keyof T]: K extends "id" ? K : never } extends { [P in keyof T]: infer V } ? V : "miss";
type Dict = { [k: string]: string };
type Mixed = { [k: string]: string; id: string };
const key: Domain<Dict> = "id";
const numeric: Domain<Dict> = 1;
const selected: Selected<{ id: number, tag: string }> = "id";
const missed: Selected<Mixed> = "miss";
const bad: Selected<Mixed> = "id";`, [2322, 2322]);

  // A capture belongs to the true branch of the nearest conditional.
  verify(`type Scope<T> = T extends { [P in keyof T]: infer V } ? V : V;
type Outside<T> = { [P in keyof T]: infer V };
type Numeric<T> = T extends { [P in keyof T]: infer V extends number } ? V : false;
const fallback: Numeric<{ a: string }> = false;
const bad: Numeric<{ a: string }> = 1;`, [2304, 1338, 2322]);

  verify(`interface A {} interface B {}
type Allowed = A extends Record<"key", string> ? A["key"] : never;
type WrongKey = A extends { id: number } ? A["other"] : never;
type WrongOwner = A extends { id: number } ? B["id"] : never;
type WrongBranch = A extends { id: number } ? A["id"] : A["id"];`, [2339, 2339, 2339]);

  verify(`type Rest<T, K extends keyof T> = T[K] extends unknown[] ? [...T[K]] : never;
type Read<T, K extends keyof T> = T[K] extends unknown[] ? T[K][number] : never;
type Fixed<K extends string> = [...{ [P in K]: [P] }[K], boolean];
const good: Rest<{ row: [number] }, "row"> = [1];
type Wrong<T, K extends keyof T, L extends keyof T> = T[K] extends unknown[] ? [...T[L]] : never;
type Shadow<T, K extends keyof T> = T[K] extends unknown[] ? <K extends keyof T>(x: [...T[K]]) => void : never;
type Other<T, K extends keyof T> = T[K] extends unknown[] ? never : [...T[K]];
type Invalid<K extends string> = [...{ [P in K]: number }[K]];
type Optional<K extends string> = [...{ [P in K]?: [P] }[K]];`, [2574, 2574, 2574, 2574, 2574]);

  console.log('Conditional inference, indexed accesses and mapped tuple constraints passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
