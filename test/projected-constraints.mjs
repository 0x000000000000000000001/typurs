import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-projected-constraints-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
function verify(text, codes = []) {
  put('use.ts', text);
  const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
    '--skipLibCheck', '--moduleDetection', 'legacy', '--noEmit'];
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}
try {
  const keys = `type Numeric<T> = {
  [K in keyof T]-?: T[K] extends number ? K : T[K] extends boolean ? K : never
}[keyof T];
type Read<T> = { [K in Numeric<T>]: T[K] };
type Common<T,U> = { [K in Extract<keyof T,keyof U>]: [T[K],U[K]] };
type Lookup<T,K> = [K] extends [keyof T] ? T[K] : never;
type Indexed<K extends string> = ({ [P in K]: P } & { marker: boolean })[K];
`;
  verify(keys);
  verify(keys + `type Changed<T> = { [K in keyof T]: T[K] extends number ? K : "missing" }[keyof T];
type Wrong<T> = { [K in Changed<T>]: T[K] };
type Other<T,U> = { [K in Numeric<U>]: T[K] };
type Except<T,U> = { [K in Exclude<keyof T,keyof U>]: U[K] };
type Negative<T,K> = [K] extends [keyof T] ? never : T[K];
type Pair<T,K> = [K,K] extends [keyof T,unknown] ? T[K] : never;`,
    [2536,2536,2536,2536,2536]);

  // Optionality must agree for a symbolic lookup, a constrained array,
  // and a materialized value. Inherited and removed optionality differ.
  for (const [modifier, codes] of [
    ['?', [2536, 2322, 2536, 2344]],
    ['+?', [2536, 2322, 2536, 2344]],
    ['', [2741]],
    ['-?', [2741, 2741]],
  ]) {
    verify(`type Keys<T> = { [K in keyof T]${modifier}: T[K] extends number ? K : never }[keyof T];
type Read<T> = T[Keys<T>];
type MapKeys<T> = { [K in Keys<T>]: T[K] };
type Strings<T extends string[]> = T;
type Rows<T extends unknown[]> = Strings<{ [K in keyof T]${modifier}: string }>;
type Values<T> = { [K in keyof T]${modifier}: T[K] };
const present: Values<{ id: number }> = { id: 1 };
const missing: Values<{ id: number }> = {};
const fromOptional: Values<{ tag?: string }> = {};`, codes);
  }

  const proofs = `type Need<X extends {id:number}> = X;
type Users<T> = { [K in keyof T]: T[K] extends {id:number} ? Need<T[K]> : never };
type Values<X extends number[]> = X;
type Check<A,B> = [A,B] extends number[] ? Values<[A,B]> : never;
type Store<X extends Set<number>> = X;
type Elements<T> = Set<T> extends Set<number> ? Store<Set<T>> : never;
type Inner<T,K extends keyof T> = T[K] extends {id:number}
  ? <P extends keyof T>() => Need<T[K]> : never;
`;
  verify(proofs);
  verify(proofs + `type Swapped<A,B> = [A,B] extends number[] ? Values<[B,A]> : never;
type Miss<T,K extends keyof T,L extends keyof T> =
  T[K] extends {id:number} ? Need<T[L]> : never;
type Shadow<T,K extends keyof T> = T[K] extends {id:number}
  ? <K extends keyof T>() => Need<T[K]> : never;
type MappedShadow<T,K extends keyof T> = T[K] extends {id:number}
  ? { [K in keyof T]: Need<T[K]> } : never;
type Opposite<T,K extends keyof T> = T[K] extends {id:number} ? never : Need<T[K]>;`,
    [2344,2344,2344,2344,2344]);

  const properties = `type OnlyText<X extends string> = X;
type Read<T extends {meta?: {tag: string}}> = NonNullable<T["meta"]>["tag"];
type Checked<T extends {meta?: {tag: string}}> = OnlyText<Read<T>>;
type Format<T extends {meta?: {tag: string}}, R extends string = Read<T>> = R;
type Dict<T extends {dict?: {[key:string]: string}}> =
  { [K in keyof T["dict"]]: OnlyText<NonNullable<T["dict"]>[K]> };
`;
  verify(properties);
  verify(properties + `type Num<T extends {meta?: {tag: number}}> = NonNullable<T["meta"]>["tag"];
type Alias<T extends {meta?: {tag: number}}> = OnlyText<Num<T>>;
type Direct<T extends {meta?: {tag: number}}> = OnlyText<NonNullable<T["meta"]>["tag"]>;
type Other<T extends {meta?: {tag: string}}> = NonNullable<T["meta"]>["missing"];
const value: Read<{meta:{tag:"done"}}> = "wrong";`, [2344,2344,2536,2322]);

  // Numeric, symbol and patterned signatures cannot constrain extra
  // string properties introduced by a subtype of the dictionary.
  for (const [domain, codes] of [
    ['string', []], ['string | symbol', []],
    ['number', [2344]], ['symbol', [2344]], ['number | symbol', [2344]],
    ['`prefix${string}`', [2344]],
  ]) {
    verify(`type TextOnly<T extends string> = T;
type Read<T extends { dict?: { [name: ${domain}]: string } }> =
  { [K in keyof T["dict"]]: TextOnly<NonNullable<T["dict"]>[K]> };`, codes);
  }

  verify(`type Rows<A extends any[]> = A;
type Filled<T extends any[]> = T extends number[] ? Rows<{[K in keyof T]: 0}> : never;
type Mutable<T extends readonly any[]> = Rows<{-readonly [K in keyof T]: string}>;
type Frozen<T extends readonly any[]> = Rows<{[K in keyof T]: 0}>;
type ReadOnly<T extends any[]> = Rows<{readonly [K in keyof T]: 0}>;`, [2344,2344]);

  verify(`type Linked<T,K extends string> = { [P in K]: {next:Linked<T,K>} }[K];
type Link = Linked<number,"child">;
type Cycle<T,K extends string> = { [P in K]: Cycle<T,P> }[K];
type Empty = Cycle<number, never>;
type Failure = Cycle<string, "loop">;
type Nested<K extends string> = { [P in K]: Nested<K>[] }[K];
type BadArray = Nested<"children">;
type Callback<K extends string> = { [P in K]: () => Callback<K> }[K];
type Deferred = Callback<"next">;`, [2615,2615]);

  verify(`class Left { protected value = 0 }
class Right { protected value = 0 }
class Child extends Left {}
type Shared = (Left | Child)["value"];
type Combined = (Left | (Left & Right))["value"];
type Mismatch = (Left | Right)["value"];`, [2339]);
  console.log('Projected key domains, branch constraints and guarded member reads verified');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
