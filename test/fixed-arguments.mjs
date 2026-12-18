import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-fixed-arguments-'));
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
  verify(`declare function use(label: string, fn: (x: number) => string): string;
const ok = use('hello', n => n.toFixed());
const problem = use(1, n => n.missing());
declare function pair(n: number, x: number): void;
pair(true, false);
pair("x", use("ok", s => s.missing()));`, [2345, 2339, 2345, 2345, 2339]);
  verify(`type Take<A> = (x: A, times?: number) => A;
declare const f: Take<"a" | "b">;
const x = f("a", 1);
f("b", undefined);
f("c");
f("a", true);
declare function value(): { item: number }["item"];
const bad: string = value();
declare function make<T>(arg: T): T;
const result: number = make<number>(value());`, [2345, 2345, 2322]);
  verify(`declare function read(this: { x: number }, a: number): number;
const obj = { x: 1, read };
const n = obj.read(1);
read(1);
declare function log(...args: string[]): void;
log(...['ok', 'also']);
log("ok", false);
declare function convert(x: number): string;
declare function convert(x: string): number;
const a: number = convert("1");
const b: string = convert(2);
const strings = [1, "x"].filter((x): x is string => typeof x === "string");
const c: string[] = strings;`, [2684, 2345]);
  // Function assignments observe the same minimum arity as direct calls.
  verify(`type Done = string | void;
declare let run: (x: boolean, y: Done, z: void, opt?: string) => number;
declare let fixed: (...args: [string, void]) => void;
declare let optional: { finish(value: void): void };
const shorter: (v: boolean) => number = run;
const handler: (s: string) => void = fixed;
const finish: () => void = optional.finish;
run(true);
const tooShort: () => number = run;`, [2322]);
  verify(`declare let no: (x: undefined) => void;
declare let middle: (x: void, y: number) => void;
const a: () => void = no;
const b: () => void = middle;
no();`, [2322, 2322, 2554]);
  verify(`type Absent<T> = T | void;
type Item = { a: any };
declare const u: (x: Absent<unknown>) => void;
declare const a: (x: Item["a"] | void) => void;
declare const c: (x: void | (any & string)) => void;
declare const keep: (x: void | (any & never)) => void;
declare const unit: (x: void & unknown) => void;
const v: () => void = u;
u();
const b: () => void = a;
const d: () => void = c;
const e: () => void = keep;
const l: () => void = unit;`, [2322, 2554, 2322, 2322]);
  verify(`type Input = void;
declare function f<Input>(x: Input): void;
declare function h<T>(x: T | void): void;
declare function identity<T>(x: T): T;
const g: () => void = f;
const t: () => void = h;
const id: () => void = identity;`, [2322, 2322]);
  console.log('Fixed parameters, contextual callbacks and variable signatures passed');
} finally { rmSync(cwd, { recursive: true, force: true }); }
