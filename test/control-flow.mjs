import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-flow-'));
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

async function execute(bin, dir) {
  run(bin, ['--outDir', dir, 'main.mts'], 0);
  const output = join(cwd, dir, 'main.mjs');
  const js = readFileSync(output, 'utf8');
  assert.doesNotMatch(js, /catch\s*\([^)]*:/);
  assert.doesNotMatch(js, /import[^;]*shadow/);
  const ns = await import(pathToFileURL(output));
  assert.deepEqual(ns.iterate(), [6, 11, "ab", 9, 3]);
  assert.equal(await ns.asyncPairs(), 10);
  assert.deepEqual(ns.gather([2, 4], true), ["start", 2, 4, "end"]);
  assert.deepEqual(ns.gather([], false), ["end"]);
  assert.deepEqual([ns.choose(null), ns.choose(0), ns.choose(1)], [2, 1, 0]);
  assert.deepEqual([ns.run(4), ns.run('abc'), ns.run(null)], [11, 12, 1]);
  assert.deepEqual([ns.route(1), ns.route(2), ns.route(3)], ['small', 'small', 'large']);
  assert.deepEqual([ns.describe({ kind: 'text', text: 'abcd' }), ns.describe({ kind: 'count', count: 8 })], [4, 8]);
}

try {
  put('step.mts', 'export const step = 1; export const shadow = 999; export const first = 1;');
  put('main.mts', `
    import { step, shadow, first } from "./step.mjs";
    export function iterate() {
      debugger;
      let total = 0;
      for (let i: number = 0, end: number = 3; i < end; i++, end--) total += i + end;
      const records: [string, number][] = [["a", 5], ["b", 6]];
      const target = { value: 0 };
      let label: string, count: number;
      let names = "";
      let sum = 0;
      for ([label, count] of records) { names += label; sum += count; }
      for (target.value of [7,9]) {}
      let nested = 0;
      for (const { data: [value], ...rest } of [{data:[1], delta:2}]) nested += value + rest.delta;
      if (false) debugger;
      return [total, sum, names, target.value, nested];
    }
    export function gather(input: number[], labeled: boolean) {
      const values = [];
      for (const n of input) values[values.length] = n;
      if (labeled) values.unshift("start");
      values.push("end");
      return values;
    }
    export async function asyncPairs() {
      const pairs: [number, number][] = [[1, 2], [3, 4]];
      let total = 0;
      for await (const [a, b] of pairs) total += a + b;
      return total;
    }
    export function choose(value: number | null): number {
      let calls = 0;
      function fallback() { calls++; return 2; }
      value || fallback();
      value ?? fallback();
      return calls;
    }
    export function run(input: number | string | null): number {
      let total = 0;
      outer: for (let i = 0; i < 3; i++) {
        try {
          switch (typeof input) {
            case "number": if (i === 0) continue outer; total += input; break;
            case "string": throw input;
            default: break outer;
          }
        } catch (shadow: unknown) {
          if (typeof shadow === "string") total += shadow.length;
        } finally { total += step; }
      }
      return total;
    }
    export function route(n: 1 | 2 | 3): string {
      switch (n) {
        case first: case 2: { const small: 1 | 2 = n; return "small"; }
        default: { const large: 3 = n; return "large"; }
      }
    }
    type Item = { kind: "text", text: string } | { kind: "count", count: number };
    export function describe(item: Item): number {
      switch (item.kind) {
        case "text": return item.text.length;
        case "count": return item.count;
      }
    }
  `);
  await execute(cli, 'native');
  if (reference) await execute(reference, 'reference');

  check(`
    function set(x: boolean): number {
      let n: number;
      try { if (x) { n = 1; } else { n = 2; } } catch { n = 3; }
      return n;
    }
    function assign(x: 1 | 2): 2 { switch (x) { case 1: x = 2; break; } return x; }
    function skip(x: 1 | 2): 1 { switch (x) { case 1: break; case 2: throw 0; } return x; }
    function forever(x: number): never { while (true) { switch (x) { case 1: break; default: continue; } } }
    function nested(): number { try { try { throw 1; } finally {} } catch (e: any) { return e; } }
    function always(): number { try {} finally { return 1; } }
    function bool(b: boolean): boolean { switch (b) { case true: return b; case false: return b; } }
    let count = 0;
    a: b: while (count < 2) { count++; continue a; }
    done: { if (count) break done; }
  `, []);
  check(`
    try { throw 1; } catch (e) { e.message; }
    try {} catch (e: number) {}
    try {} catch (e: unknown) { const n: number = e; }
    try {} catch (e = 1) {}
    try {} catch (e) { let e = 2; }
    e;
    try {} catch (e: any) {} finally { e; }
  `, [18046, 1196, 2322, 1197, 2492, 2304, 2304]);
  check(`
    function f(x: "x" | "y"): number { switch (x) { case "x": return 1; } }
    function g(x: 1 | 2): number { switch (x) { case 1: break; case 2: return 1; } }
    function h(x: number): number { try { return 1; } catch {} }
    function u(x: 1 | 2) { switch (x) { case 1: case 2: const n: 1 = x; } }
    function v(x: string) { switch (x) { case 1: break; case true: break; } }
    function w(x: number) { switch (x) { case 1: let n = 2; break; default: n; } }
    switch (0) { default: break; default: break; default: break; }
  `, [2366, 2366, 2366, 2322, 2678, 2678, 2454, 1113]);
  check(`
    switch (0) { case 0: continue; }
    break;
    continue;
    break nowhere;
    here: { continue here; }
    again: while (true) { again: while (false) {} break; }
    outer: while (true) { const f = () => { break outer; continue; }; break; }
  `, [1104, 1105, 1104, 1116, 1115, 1114, 1107, 1107]);
  check(`
    class ParseFailure extends Error {}
    const opts: ErrorOptions = { cause: 1 };
    const ctor: ErrorConstructor = Error;
    const err: Error = new ParseFailure("failed", opts);
    const msg: string = TypeError("invalid").message;
    const detail: string = new ctor("oops").toString();
    function local(Error: (x: number) => string) { return Error(1); }
    function unwrap(value: unknown): string {
      try { throw value; }
      catch (reason) {
        if (reason instanceof Error) return reason.message;
        if (Error.isError(reason)) return reason.name;
        return "";
      }
    }
  `, []);
  check(`
    try {} catch (reason: Error) { reason.message; }
    const e = new Error("failed");
    const bad: string = e.cause;
    const stack: string = e.stack;
    Error(1);
    new TypeError(false, {});
    new Error(false, {});
    Error("text", { bad: 2 });
  `, [1196, 2322, 2322, 2769, 2769, 2345, 2353]);

  check(`
    if (false) {} if (1) {} if (0) {} if (true) {}
    if (("test")) {} if ("") {} if (/abc/) {}
    if (2) {} while (null) {} for (; undefined; ) {}
    !({}); const n = [] ? 4 : 5;
    if (() => false) {} if (void 1) {}
    declare const b: boolean;
    if (b ? 2 : 3) {} if (b ? 0 : 3) {}
    if (\`a\${1}\`) {} if (\`\`) {}
    declare const x: "yes"; if (x) {}
  `, [2872, 2873, 2872, 2872, 2873, 2873, 2872, 2872, 2872, 2873, 2872, 2873]);

  check(`
    type Nothing = void;
    declare function log(): Nothing;
    if (log()) {} while (log()) {}
    const a = log() || true;
    const b = log() && false;
    const c = !log(); const d = log() ? 1 : 0;
    const e = log() ?? 1;
  `, [1345, 1345, 1345, 1345, 1345, 1345]);

  check(`
    declare const n: number;
    n === NaN; ((NaN)) != n; n < NaN; n !== Number.NaN;
    function local(NaN: number) { return NaN === n; }
    declare const x: any;
    x !== {}; x == []; /test/ === x; x == function () {};
    x === ({}); ([]) === x; ({} as any) == x;
    x === (() => false); x === new Error();
    const empty = {}; n == empty; n === {}; (NaN as number) === "no";
  `, [2845, 2845, 2839, 2839, 2839, 2839, 2367, 2839, 2367]);

  check(`
    declare let maybe: number | null;
    declare let b: boolean;
    const a = (maybe = null) ?? 2;
    const c = ((b ? 1 : 2)) ?? 1;
    const d = (b ? null : undefined) ?? 0;
    const e = (b ? null : 1) ?? 0;
    const f = (null as any) ?? 1;
    const g = maybe ?? 0 ?? 1;
    const h = ("one" ?? "two") ?? "three";
    function local(undefined: string) {
      if (undefined) {} return undefined ?? "x";
    }
  `, [2871, 2869, 2871, 2871, 2869, 2869, 2869]);

  check(`
    declare let x: string | null | undefined;
    declare let flag: boolean;
    const a = (x ??= null) ?? 0;
    const b = (x ||= null) ?? 0;
    const c = (x &&= null) ?? 0;
    const d = (flag ? x ?? null : null) ?? 0;
    const e = (x ??= "default") ?? 0;
    const f = (flag, null) ?? 0;
    function* it() { const n = (yield "next") ?? 1; }
  `, [2869, 2695, 2871, 7057]);

  check(`
    declare const f: () => void;
    declare const maybe: (() => void) | undefined;
    declare const p: Promise<number>;
    declare const obj: { step(): void; value: number };
    if (f) {} if (f) { f(); } if (maybe) { maybe(); }
    if (obj.step) { obj.value; }
    if (obj.step) { obj.step(); }
    if (p) {} if (p) { p; }
    f && f(); f && 1; f || 1;
    if (f || f) {} if (maybe || f) {}
    enum Flag { No, Yes }
    if (Flag.No || Flag.Yes) {}
    const alias = Flag; if (alias.No) {}
  `, [2774, 2774, 2801, 2774, 2774, 2774, 2774, 2845, 2845, 2845]);

  check(`
    declare let a: { x: number };
    declare let b: { x: number } | undefined;
    const u: { x: number } = a || { x: 2, bad: 0 };
    const v: { x: number } = b || { x: 2, bad: 0 };
    const w: { x: number } = { x: 1, bad: 0 } && a;
    declare const q: boolean;
    const x: false | string = q && "ok";
    const z: string = q && "ok";
  `, [2353, 2872, 2322]);

  check(`
    const primitive: Object = "value";
    const overridden: Object = { valueOf: () => 1 };
    const empty: {} = { toString: false };
    const invalid = { toString: 3 };
    const bad: Object = invalid;
    const other: Object = { toString: 3 };
    function compare<T, U, V extends T>(a: T, b: U, c: V) {
      a === b; b < a; a === c; c >= a;
    }
  `, [2322, 2322, 2367, 2365]);

  check(`
    type Item = { type: "a", cb: (v: string) => void } | { type: "b", cb: (v: number) => void };
    declare function accept(input: Item): void;
    accept({ type: \`\${"a"}\`, cb: v => { v.toUpperCase(); } });
  `, []);
  // The flow limit applies when the next reference needs the accumulated
  // mutations. An explicit type avoids the evolving-array chain entirely.
  check('const xs = [];\n' + 'xs.push(1);\n'.repeat(2000), []);
  check('const xs = [];\n' + 'xs.push(1);\n'.repeat(2000) + 'xs;', [2563]);
  check('const xs = [];\n' + 'xs[0] = 1;\n'.repeat(2001), [2563]);
  check('const xs: number[] = [];\n' + 'xs.push(1);\n'.repeat(2001), []);
  check(`
    type Info = { label: string } & { id: number };
    type Result = { error?: never, value: string } | { error: Info, value?: never };
    function unwrap(r: Result): string {
      if (r.error) throw r.error;
      return r.value;
    }
    function branded(text: (string & { brand: 1 }) | undefined) {
      if (!text) { const onlyAbsent: undefined = text; }
    }
  `, [2322]);

  check(`
    type Entry = { label: string; size: number };
    declare function partial(x: unknown): x is Partial<Entry>;
    declare function table(x: unknown): x is Record<string, unknown>;
    function read(x: {} | undefined) {
      if (partial(x)) {
        const label: string | undefined = x.label;
        const size: number = x.size;
      } else {
        const absent: undefined = x;
      }
      if (table(x)) { const value: unknown = x["key"]; }
    }
  `, [2322, 2322]);

  check(`
    interface Left { left: number }
    interface Right { right: number }
    declare const left: { new(): Left } & { tag: string };
    declare const mixed: { new(n: number): Left } & { new(s: string): Right };
    declare const custom: { new(): Left } & { prototype: Right };
    function inspect(x: Left | Right) {
      if (x instanceof left) { x.left; x.right; } else { x.right; }
      if (x instanceof mixed) { x.left; x.right; }
      if (x instanceof custom) { x.right; x.left; }
    }
  `, [2339, 2339, 2339, 2339]);

  check(`
    type Message = { tag: "id"; id: number } | { tag: "text"; text: string };
    const key = "tag";
    function visit<T extends Message>(x: T) {
      if (x[key] === "id") {
        const original: T = x;
        const { tag, ...payload } = x;
        const id: number = x.id;
        payload.id;
        x.text;
      } else {
        const { text } = x;
        const fresh: T = { tag: "text", text };
      }
    }
    function dynamic(x: Message, k: "tag") {
      if (x[k] === "id") x.id;
      if (x["tag"] === "text") x.text;
    }
    function write(x: { active: boolean }) {
      if (x["active"] === false) x["active"] = true;
    }
  `, [2339, 2339, 2322, 2339]);

  // Testing a property's primitive type does not by itself identify
  // which object supplied that property.
  check(`
    type Reply = { value: string; label: string } | { value: number; count: number };
    function generic<T extends Reply>(x: T) {
      if (typeof x.value === "string") return x.label;
      if (typeof x.value === "number") return x.count;
    }
    function indexed(x: Reply) {
      if (typeof x["value"] === "string") return x.label;
      if (x["value"] === 123) return x.count;
    }
    type Choice = { type: string; label: string } | { type: false; count: number };
    function choose<T extends Choice>(x: T) {
      if (typeof x.type === "string") return x.label;
      if (x["type"] === false) return x.count;
    }
    type Pending<T> = { type: T; label: string } | { type: false; count: number };
    function unresolved<T extends string>(x: Pending<T>) {
      if (typeof x["type"] === "string") return x.label;
      if (x["type"] === false) return x.count;
    }
  `, [2339, 2339, 2339, 2339, 2339, 2339]);

  check(`
    type First = { first: string };
    type Second = { second: number };
    declare const broad: { new(): First; prototype: unknown };
    declare const either: { new(): First; prototype: First | Second };
    function inspect(x: First | Second) {
      if (!(x instanceof broad)) { const impossible: never = x; }
      if (!(x instanceof either)) { const impossible: never = x; }
    }
  `, [2322, 2322]);

  check(`
    type Text = { kind: "text"; value: string; label: string };
    type Count = { kind: "count"; value: number; count: number };
    function explicit<T extends Text | Count>(x: T & Text) {
      const copy = { ...x };
      const { kind, ...rest } = x;
      const label: string = copy.label;
      const value: string = rest.value;
      copy.count;
      rest.count;
    }
    function narrowed<T extends Text | Count>(x: T) {
      if (x.kind !== "text") return;
      const copy = { ...x };
      const { kind, ...rest } = x;
      copy.label;
      const value: string = rest.value;
    }
  `, [2339, 2339, 2339, 2322]);

  check('try {}', [1472]);
  check('switch (1) { case : break; }', [1109]);
  check('switch (1) { case 1 break; }', [1005]);
  console.log('Conditions, switch narrowing, labelled jumps, catch scopes, finally and emitted execution passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
