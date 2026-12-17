import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-guarded-access-'));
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
  verify(`const nameKey = "name";
function label(item: {name?: {text?: string}}) {
  if (item[nameKey] && item.name["text"]) {
    const value: string = item["name"].text;
    return item.name.text.toUpperCase();
  }
}
function generic<K extends string>(record: Record<K, string | undefined>, k: K) {
  if (record[k] !== undefined) return record[k].length;
}
function stable(record: Record<string, number | undefined>, k: string) {
  if (record[k] === undefined) return 0;
  return record[k].toFixed();
}
enum Field { First, Last }
declare const names: { [K in Field]: string | null };
if (names[Field.First] !== null) names[Field.First].toUpperCase();`);

  // Narrow the read without changing the receiver or the write type.
  verify(`class Account {
  private disabled = false;
  check(): this {
    if (this.disabled) throw new Error();
    return this;
  }
  disable(): this {
    if (!this.disabled) {
      const wasDisabled: false = this.disabled;
      this.disabled = true;
    }
    return this;
  }
  invalid(): void {
    if (this.disabled) this.disabled = 0;
  }
}
function flip(flags: { done: boolean }) {
  if (!flags.done) flags.done = true;
  if (flags.done) flags.done = "off";
}`, [2322, 2322]);

  verify(`function clear(x: {name?: string}, reset: boolean) {
  if (x["name"]) { x.name = undefined; const after: string = x["name"]; }
  if (x.name) { x["name"] = undefined; const after: string = x.name; }
  if (x["name"]) { x = {}; const after: string = x.name; }
  if (x["name"]) { if (reset) x.name = undefined; const after: string = x.name; }
  if (x["name"]) { delete x.name; const after: string = x.name; }
  if (x["name"]) { const saved = (x.name = undefined); const after: string = x.name; }
  if (x["name"]) { const fn = () => { const later: string = x.name; }; }
}`, Array(7).fill(2322));

  verify(`function nestedWrites(obj: {value?: string}, flag: boolean) {
  if (obj.value) {
    if (flag && (obj.value = undefined)) {}
    const after: string = obj.value;
  }
  if (obj.value) {
    const saved = (obj.value = undefined, obj.value);
    const after: string = saved;
  }
  if (obj.value) {
    for (let i = 0; i < 2; i++) {
      const current: string = obj.value;
      obj.value = undefined;
    }
    const after: string = obj.value;
  }
  if (obj.value) {
    (() => { obj.value = undefined; })();
    const after: string = obj.value;
  }
}`, Array(5).fill(2322));

  verify(`function index(xs: (number | undefined)[], i: number, j: number) {
  if (xs[i] !== undefined) {
    const here: number = xs[i];
    const other: number = xs[j];
    xs[i] = undefined;
    const after: number = xs[i];
  } else {
    const missing: number = xs[i];
  }
}
function shadow(obj: {id?: string}, flag: boolean) {
  if (obj["id"]) {
    if (flag) { const obj: {id?: string} = {}; const inner: string = obj.id; }
    const outer: string = obj.id;
  }
}
function unstable(dict: Record<string, string | undefined>, key: string) {
  if (dict[key]) { key = "other"; const value: string = dict[key]; }
}`, Array(5).fill(2322));

  verify(`type Reply = {value: string; label: string} | {value: number; count: number};
function read(x: Reply) {
  if (typeof x["value"] === "string") {
    const value: string = x.value;
    x.label;
  }
}
function nested(x: {data: {choice: {tag:"ok"; value:number} | {tag:"error"; reason:string}}}) {
  switch (x["data"].choice["tag"]) {
    case "ok": return x.data["choice"].value;
    case "error": return x["data"]["choice"].reason;
  }
}`, [2339]);

  verify(`function query(obj: {meta?: {label?: {value: string}}}) {
  if (obj.meta) {
    type Before = typeof obj.meta.label.value;
    if (obj.meta.label) {
      type After = typeof obj.meta.label.value;
      const label: string = obj.meta.label.value;
    }
  }
}`, [2532]);

  verify(`type Slot = {name?: string};
declare function consume(token: unknown, label: string): void;
function order(s: Slot) {
  if (s["name"]) consume(s.name = undefined, s.name);
  if (s.name) { const tuple: [unknown, string] = [s.name = undefined, s["name"]]; }
  if (s.name) { const row = { first: s.name = undefined, second: s.name }; const v: string = row.second; }
  if (s.name) { const row = { [(s.name = undefined, "a")]: true }; const v: string = s.name; }
  if (s.name) { const label: string = (s.name = undefined) || s.name; }
  if (s.name) { for (const id of [1]) s.name = undefined; const v: string = s.name; }
  if (s.name) { for (s.name of [undefined]) { const v: string = s.name; } }
}`, [2345, ...Array(6).fill(2322)]);

  // Multiple guards can be lost at different positions in the same list.
  // Checking a later operand must preserve all unaffected siblings.
  for (const width of [1, 96]) {
    const prefix = Array(width).fill("pair.a, pair.b").join(", ");
    verify(`declare function collect(...values: string[]): void;
function sequence(pair: { a?: string; b?: string }) {
  if (pair.a && pair.b) {
    collect(${prefix}, (pair.a = undefined, "reset"), pair.b,
      pair.a, (pair.b = undefined, "reset"), pair.b);
  }
}`, [2345]);
  }

  verify(`function queries(item: {label?: string}, reset: boolean) {
  if (item.label) {
    type Prior = typeof item.label;
    item["label"] = undefined;
    type MissingLabel = typeof item.label;
    const valid: Prior = "ready";
    const current: MissingLabel = undefined;
    const wrong: MissingLabel = "past";
  }
  if (item.label) { delete item.label; const wrong: typeof item.label = "deleted"; }
  if (item.label) {
    if (reset) item.label = undefined;
    const maybe: typeof item.label = undefined;
    const present: string = item.label;
  }
}`, [2322, 2322, 2322]);

  verify(`enum Key { Name = "name" }
function update(s: {name?: string}) {
  const nameKey = Key.Name;
  if (s[nameKey]) {
    const {name} = s;
    let label: string;
    ({name: label} = s);
    const cloned: string = name;
    [label] = ["next"];
    (() => 42)();
    const optional: string = s?.["name"];
    const asserted: string = s!.name;
    const row = { [s.name = "renamed"]: true };
    const after: string = s.name;
    s.name += "!";
    const suffix: string = s.name;
  }
}`);

  console.log('Guarded indexed reads, qualified names, writes and shadowing verified');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
