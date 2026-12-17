import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-flow-implications-'));
const put = (name, source) => writeFileSync(join(cwd, name), source);

function run(bin, args, expected, strict = true) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false', '--skipLibCheck'];
  if (!strict) options.splice(1, 0, 'false');
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const text = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, text);
  return [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

function check(source, codes, sameInLooseMode = false) {
  put('case.mts', source);
  const args = ['--noEmit', 'case.mts'];
  const status = codes.length ? 2 : 0;
  const found = run(cli, args, status);
  assert.deepEqual(found.map(d => d[2]), codes, source);
  if (reference) {
    assert.deepEqual(found, run(reference, args, status), source);
    // typurs always uses strict checking. The selected fixtures also
    // have the same diagnostics with TypeScript's strict mode disabled.
    if (sameInLooseMode) assert.deepEqual(found, run(reference, args, status, false), source);
  }
}

try {
  check(`type Reply = { kind: "ok"; value: number } | { kind: "error"; reason: string };
declare function poll(): Reply;
declare function log(): void;
function parse(value: Reply, other: Reply) {
  if ((log(), value).kind === "ok") {
    value.value.toFixed();
    value.reason;
    other.value;
  } else value.reason.toUpperCase();
}
function consume() {
  let reply: Reply;
  if ((reply = poll()).kind === "ok") {
    reply.value.toFixed();
    reply.reason;
  } else {
    reply.reason.toUpperCase();
    reply.value;
  }
  reply.kind;
}
function refresh(reply: Reply) {
  if (reply.kind === "error") {
    if ((reply = poll(), reply).kind === "error") return reply.reason;
    const stale: never = reply;
    return reply.value;
  }
}
declare function invalid(): { text: string };
function write() {
  let reply: Reply;
  if ((reply = invalid()).kind === "ok") reply.value;
}
function store(target: { size: number }) {
  let text: boolean | string = false;
  (text = "abc", target).size = text.length;
  const stale: boolean = text;
}`, [2339, 2339, 2339, 2339, 2322, 2322, 2339, 2322], true);

  check(`function choose() {
  let offset: 0 | 1 = 0;
  let score: 0 | 1 | 5;
  [{ [(offset = 1)]: score } = [5, offset] as const] = [];
  const fresh: 1 = offset, known: 0 = score;
  const previous: 0 = offset, wrong: 5 = score;
}
function fallback() {
  let offset: 0 | 1 = 1;
  let score: 0 | 1 | 5;
  [{ [offset]: score } = [5, offset = 0] as const] = [];
  const fresh: 0 = offset, known: 5 = score;
  const previous: 1 = offset, wrong: 0 = score;
}
class Vault { private id = 0; }
let output: number;
const key = "id";
({ [key]: output } = new Vault());`, [2322, 2322, 2322, 2322, 2341], true);

  check(`type Packet = [number, boolean] | [number, string, string];
function unpack([n, value, suffix]: Packet) {
  const valid: string | undefined = suffix;
  const required: string = suffix;
}
function invalid([, , , missing]: Packet) {}
type Flags = ["a" | "b", 0] | ["b" | "c", 1];
function decode([tag, n]: Flags) {
  if (tag !== "a" && tag === "b") {
    const first: 0 = n;
    const second: 1 = n;
  }
  if (tag === "c") {
    const right: 1 = n;
    const wrong: 0 = n;
  }
}`, [2322, 2339, 2322, 2322, 2322]);

  check(`type Batch = ["one", number] | ["pair", number, number] | ["empty"];
function total([mode, ...sizes]: Batch) {
  const values: number[] = sizes;
  const labels: string[] = sizes;
}
type Entry = readonly ["x", readonly [string]]
  | readonly ["x" | "z", readonly [string, string]]
  | readonly ["z", readonly [string, string, string]];
function dimension([tag, parts]: Entry) {
  switch (tag) {
    case "x":
      switch (parts.length) {
        case 1: case 2: return;
      }
    case "z":
      const width: 2 | 3 = parts.length;
      const incorrect: 3 = parts.length;
  }
}`, [2322, 2322], true);

  check(`enum Kind { Start = "start", End = "end" }
type Item = { type: "start"; id: number } | { type: "end"; desc: string };
function inspect(item: Item) {
  if (item.type === Kind.Start) return item.id;
  if (item.type === Kind.End) return item.desc;
  const empty: never = item;
}
function incomplete(item: Partial<Item>) {
  if (item.type !== undefined) switch (item.type) {
    case "start": return item.id;
    case "end": return item.desc;
    default:
      const empty: never = item.type;
      const owner: never = item;
  }
}
function standalone(item: { type: "start" }) {
  if (item.type !== "start") {
    const empty: never = item.type;
    const owner: never = item;
  }
}
function optional(item: Item | undefined) {
  switch (item?.type) {
    case "start": return item.id;
    case "end": return item.desc;
    case undefined: return;
    default: const none: never = item;
  }
}`, [2322, 2322]);

  check(`type Render = (n: number) => string;
function dispatch<F extends Render, V extends { text: string }>(x: F | V): string {
  switch (typeof x) {
    case "function": return x(42);
    case "object": return x.text;
  }
}
function route(x: number | boolean | string) {
  switch (typeof x) {
    case "number": return x.toFixed();
    case "string": x.toUpperCase();
    case "number": return x.length;
    case "boolean": return x;
  }
  const empty: never = x;
}
function omitted(x: number | string): string {
  switch (typeof x) { case "string": return x; }
}
function indirect(x: number | string): string {
  const key = "string";
  switch (typeof x) { case key: return x; case "number": return x.toFixed(); }
}`, [2366, 2366, 2322, 2339]);

  check(`function exhaust(code: 1 | 2) {
  switch (code) { case 1: return; case 2: return; }
  const empty: never = code;
}
function breaks(code: 1 | 2) {
  switch (code) { case 1: return; case 2: break; }
  const empty: never = code;
}
function explicit(code: 1 | 2) {
  switch (code) { case 1: return; default: return; }
  const empty: never = code;
}
function ordinary(code: 1 | 2) {
  switch (code) { case 1: return; case 1: const stillOne: never = code; }
}`, [2322, 2322, 2322], true);
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
