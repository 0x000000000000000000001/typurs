import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const options = ['--ignoreConfig', '--pretty', 'false', '--target', 'esnext', '--module',
  'esnext', '--moduleResolution', 'bundler', '--moduleDetection', 'force', '--noEmit'];

function check(main, codes, { files = {}, both = false } = {}) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-reduction-'));
  try {
    for (const [file, text] of Object.entries({ ...files, 'main.ts': main })) writeFileSync(join(cwd, file), text);
    function run(bin, strict = true) {
      const flags = strict ? ['--strict'] : ['--strict', 'false'];
      const p = spawnSync(bin, [...options, ...flags, 'main.ts'], { cwd, encoding: 'utf8', timeout: 15000 });
      assert.ifError(p.error);
      assert.equal(p.signal, null);
      const output = p.stdout + p.stderr;
      const diagnostics = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
        .map(([, file, line, col, code]) => [basename(file), Number(line), Number(col), Number(code)]).sort();
      assert.deepEqual(diagnostics.map(d => d[3]).sort(), [...codes].sort(), bin + '\n' + main + '\n' + output);
      assert.equal(p.status, codes.length ? 2 : 0, output);
      return diagnostics;
    }
    const actual = run(cli);
    if (reference) {
      assert.deepEqual(actual, run(reference), main);
      // These cases have the same verdict under both TS null-checking modes.
      if (both) assert.deepEqual(actual, run(reference, false), main);
    }
  } finally {
    rmSync(cwd, { recursive: true, force: true });
  }
}

check(`import type { Message, Request, Checks } from "./messages";
declare const request: Request;
const message: Message = request;
type Valid = Checks<Request>;
declare const invalid: { kind: "open" | "save"; payload: number };
const rejected: Message = invalid;
type Invalid = Checks<typeof invalid>;`, [2322, 2344], { both: true, files: {
  'messages.ts': `type Payload = { payload: string };
export type Message = ({ kind: "open" } & Payload) | ({ kind: "save" } & Payload);
export type Request = { kind: "open" | "save"; payload: string };
export type Checks<T extends Message> = T;`,
} });

check(`declare const packet: { kind: 1 | 2; side: "l" | "r" };
type Three = {kind:1, side:"l"} | {kind:1, side:"r"} | {kind:2, side:"l"};
const missing: Three = packet;
const full: Three | {kind:2, side:"r"} = packet;
declare const record: {kind: 1 | 2, data: number};
const overlap: {kind:1}|{kind:2}|{kind:2, data:string} = record;
declare const row: {kind: 1 | 2};
const indexed: ({kind:1} & Record<string,1>) | ({kind:2} & Record<string,2>) = row;
declare const state: boolean;
const bool: true | false = state;
const wrong: true | 0 = state;`, [2322, 2322, 2322, 2322], { both: true });

check(`declare const entry: { value?: number };
const result: {value?: undefined} | {value: number} = entry;
const absent: {value: 1} | {value: 2} = entry;
declare const tagged: [type: "a" | "b", data: number];
const event: ["a", number] | ["b", number] = tagged;
const wrong: ["a", string] | ["b", number] = tagged;
declare const list: [(1 | 2)?];
const required: [1?] | [2] = list;
declare const frozen: readonly ["a"|"b"];
const mutable: ["a"]|["b"] = frozen;`, [2322, 2322, 2322, 2322]);

check(`type N = 0 | 1 | 2;
declare const source: {a:N, b:N, c:N};
type Wide = {a:0, b:N, c:N} | {a:1, b:N, c:N} | {a:2, b:N, c:N}
 | {a:N, b:0, c:N} | {a:N, b:N, c:1};
const excessive: Wide = source;`, [2322], { both: true });

check(`var tuple: [1, 2?];
var tuple: [x: 1, y?: 2 | undefined];
var tuple: [1, 2 | undefined];
var tuple: readonly [1, 2?];
var tuple: [1, 3?];
type Strip<T> = { [K in keyof T]: NonNullable<T[K]> };
var tuple: Strip<[a: 1, b?: 2 | undefined]>;`, [2403, 2403, 2403]);

check(`var value: 1;
var value: 1.0 | 1e0 | 0b1;
var value: 0x1;
const decimal: 10e-1 = 1;
var value: 2;
const wrong: 0b11 = 1;`, [2403, 2322], { both: true });

check(`type Header = { id: number };
type Select = { kind: "open", path: string } | { kind: "close", code: number };
type Packet = Header & Select;
function read(p: Packet) {
  if (p.kind === "open") return p.path;
  return String(p.code);
}
type A = { a: string };
type B = { b: string };
type C = { c: string };
var bag: A & (B & C);
var bag: (A & B) & C;
var choices: A & (B | C);
var choices: (A & B) | (A & C);
var choices: A & B;
declare const missing: Select;
const incomplete: Packet = missing;`, [2403, 2322], { both: true });

check(`function choose<T extends 1 | 2, U extends 2 | 3>(x: T & U) {
  const overlap: 2 = x;
  const impossible: 1 = x;
  const retained: T & U & (1 | 2 | 3) = x;
}
function narrow<A extends number | string | undefined, B extends string | null | undefined>(x: A & B) {
  const present: string | undefined = x;
  const wrong: string = x;
}
function read<T extends string | undefined, U extends string>(x: T, y: U) {
  const either = Boolean() ? x : y;
  const value: string = either!;
  const checked: string = x!;
  const original: T = x!;
  const invalid: string = x;
  const write: T = "widened";
  const objectOnly: object = x!;
}`, [2322, 2322, 2322, 2322, 2322]);

check(`type Filter<X, Y> = X extends Y ? X : never;
function retain<T, U>(a: Extract<T, U>, b: Filter<T, U>,
  c: number extends T ? number : never, d: number extends T ? string : never) {
  const left: T = a;
  const right: U = a;
  const custom: U = b;
  const ok: T = c;
  const wrong: T = d;
}
function use<T>(fn: string extends T ? ((value: number) => T) | undefined : (value: number) => T) {
  const maybe: T | undefined = fn?.(1);
  fn?.("bad");
  const required: T = fn?.(1);
}`, [2322, 2345, 2322]);

check(`type Keep<T, U> = T extends U ? T : never;
type Replace<T, U> = T extends U ? string : never;
type Flip<X, Y> = X extends Y ? Y : never;
type Self<T> = T extends T ? T : never;
declare const first: unique symbol;
declare const second: unique symbol;
function outer<T, U>(a: Keep<"a", T>, b: Keep<any[], T>, c: Replace<number,T>,
    d: Flip<U,T>, e: Self<U>, f: typeof first extends T ? typeof second : never) {
  const valid: T = a;
  const array: T = b;
  const differentValue: T = c;
  const differentTarget: U = d;
  const shadowed: T = e;
  const wrongSymbol: T = f;
}`, [2322, 2322, 2322, 2322]);

check(`interface Open { tag: 1 | 2 }
interface Indexed { tag: 1 | 2; [key: string]: number }
type Closed = { tag: 1 | 2 };
type Dictionary = {tag:1; [key:string]:number} | {tag:2; [key:string]:number};
declare const open: Open;
declare const closed: Closed;
declare const indexed: Indexed;
const accepted: Dictionary = closed;
const explicit: Dictionary = indexed;
const rejected: Dictionary = open;
const inline: {tag:1; [key:string]:number} | {tag:2; [key:string]:number} = open;`, [2322, 2322], { both: true });

check(`function present<T extends string | null>(s:T) {
  const valid: {} = s!;
  const weak: { a?: number } = s!;
  const indexed: Record<string, number> = s!;
}
function alreadyPresent<T extends string>(s:T) {
  const valid: {} = s!;
  const weak: { a?: number } = s!;
  const indexed: Record<string, number> = s!;
}`, [2559, 2322, 2322, 2322]);

console.log('Type reduction tests passed');
