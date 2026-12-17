import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-narrowing-'));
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
  check(`type Packet = { status: 0; reason: string } | { status: 1; bytes: number };
function isSuccess(packet: Packet): packet is Extract<Packet, { status: 1 }> {
  return packet.status === 1;
}
function handle(packet: Packet, raw: unknown) {
  if (false === isSuccess(packet)) packet.reason.toUpperCase();
  if (isSuccess(packet) !== false) packet.bytes.toFixed();
  if (true === "reason" in packet) packet.reason.toUpperCase();
  if (raw instanceof Error === false) return;
  raw.message.toLowerCase();
}
`, []);

  check(`type Callable = { (): string; value: "hi" };
function call<T extends Callable | undefined>(obj: T) {
  if (obj) {
    const source: T = obj;
    const name: string = obj();
    const bad: number = obj.value;
  } else {
    const absent: undefined = obj;
  }
}
function select<T extends "up" | "down">(input: T) {
  switch (input) {
    case "up": {
      const x: T = input;
      const ok: "up" = input;
      const bad: "down" = input;
      return input.toUpperCase();
    }
    default:
      return input.toLowerCase();
  }
}
function check<T extends undefined | string | number>(input: T) {
  if (typeof input !== "undefined") {
    const narrowed: string | number = input;
    const exact: T = input;
    const bad: string = input;
  }
}
function gen<T extends Array<unknown> | undefined>(src: T) {
  if (typeof src !== "undefined") {
    const copy: unknown[] = [...src];
    const wrong: string[] = src;
    for (const x of src) {
      const bad: boolean = x;
    }
  }
}
`, [2322, 2322, 2322, 2322, 2322]);

  check(`class Parent {
  p!: string;
}
class Child extends Parent {
  c!: number;
}
class Other {
  p!: string;
}
function check(x: Parent | Child | Other | number) {
  if (x.constructor === Parent) {
    const p: Parent = x;
    const bad: Child = x;
    x.c;
  }
  if (Child === x["constructor"]) x.c;
  if (x.constructor !== Child) x.c;
  else x.c;
  if (x instanceof Parent) {
    x.p;
  } else {
    const y: Other | number = x;
    x.toFixed();
  }
}
type Variant = { tag: "left"; x: number } | { tag: "right"; y: string } | { tag: "either"; x?: string };
function handle(task: Variant, data: object, table: Record<string, string>, id: "x" | "y") {
  if ("x" in task) {
    const k: number | string | undefined = task.x;
    const bad: number = task.x;
  } else {
    const k: "right" | "either" = task.tag;
  }
  if ("user" in data) {
    const v: unknown = data.user;
    const bad: number = data.user;
  }
  if ("user" in table) {
    const v: string = table.user;
  }
  if (id in task) {
    task.x;
  }
}
`, [2741, 2339, 2339, 2339, 2322, 2322, 2339]);

  check(`class A {
  value!: string;
}
class B extends A {
  extra!: number;
}
class C extends B {
  cid!: string;
}
class X {
  value!: string;
}
type Alias = B;
function inspect(x: A | Alias | X | C | number) {
  if (x instanceof A) {
    const s: string = x.value;
    x.extra;
    if (x instanceof B) x.extra.toFixed();
  } else {
    x.toFixed();
  }
  if (x.constructor === A) x.extra;
  if (x["constructor"] !== B) x.extra;
  else x.extra.toFixed();
  if (C === x.constructor) x.cid.toLowerCase();
}
function bad<T extends X, U extends B>(input: T | U) {
  if (input instanceof A) {
    const ok: U = input;
    const err: T = input;
  } else {
    const ok: T = input;
    const err: number = input.value;
  }
}
`, [2339, 2339, 2339, 2339, 2322, 2322]);

  check(`type Item = { type: "a"; id: number } | { type: "b"; name: string };
function read(data: { node: Item }) {
  const { type: tag } = data.node;
  if (tag === "a") {
    data.node.id.toFixed();
    data.node.name;
  } else {
    data.node.name.toUpperCase();
    data.node.id;
  }
  const key = data.node.type;
  if (key === "b") data.node.name;
}
function replace(x: Item) {
  const tag = x.type;
  x = { type: "b", name: "hi" };
  if (tag === "a") x.id;
}
function unrelated(a: Item, b: Item) {
  const tag = a.type;
  if (tag === "a") {
    b.id;
    a.id;
  }
}
function mutable(a: Item) {
  let tag = a.type;
  if (tag === "a") a.id;
}
function nested(o: { item?: Item }) {
  if (o.item!.type === "a") {
    o.item!.id;
    o.item.id;
  } else o.item!.name;
  if (o.item?.type === "a") {
    o.item.id;
    o.item.name;
  } else o.item!.name;
  if (o.item?.type !== "b") {
    o.item.id;
    o.item!.id;
  } else o.item.name;
}
`, [2339, 2339, 2339, 2339, 2339, 18048, 2339, 18048]);

  check(`interface Base {
  (): Base;
  prototype: Base;
  name: string;
}
interface Derived extends Base {
  prototype: Derived;
  extra: number;
}
interface Alt {
  (): Alt;
  prototype: Alt;
  flag: boolean;
}
function handle(x: Base | Alt, y: Derived | Alt, verify: Derived) {
  if (x instanceof verify) {
    x.name;
    x.extra;
    x.flag;
  }
  if (y instanceof verify) {
    y.name;
    y.extra;
    y.flag;
  }
}
function nested(x: { item?: { tag: string; id: number } }) {
  if (x.item?.tag === "ok") x.item.id;
}
function dictionary<T extends { x: string } | { y: number }>(v: T) {
  if ("x" in v) {
    const ok: T = v;
    v.x.toUpperCase();
    v.y;
  }
}
`, [2339, 2339, 2339]);

  check(`type Other = { name: string };
function ordinary(x: number[] | Other) {
  if (0 in x) x.map((n) => n.toFixed());
  else x.name;
  if ("10" in x) x[0];
  else x.name;
  if ("length" in x) x.map((n) => n);
  else x.name;
}
function fixed(x: [number] | Other) {
  if (0 in x) x[0].toFixed();
  else x.name;
  if (1 in x) x.length;
  else x.name;
}
function optional(x: readonly [first?: number] | Other) {
  if ("0" in x) x.length;
  else x.name;
}
function rest(x: [number, ...string[]] | Other) {
  if (0 in x) x.length;
  else x.name;
  if (1 in x) x.length;
  else x.name;
  if (7 in x) x.length;
  else x.name;
}
function suffix(x: [...number[], string] | Other) {
  if (0 in x) x.length;
  else x.name;
  if (1 in x) x.length;
  else x.name;
}
function readonlyArray(x: readonly number[] | Other) {
  if (1 in x) x.length;
  else x.name;
}
function missing(x: unknown[]) {
  if (0 in x) x.length;
  else {
    const bad: string = x;
  }
}
`, [2339, 2339, 2339, 2339, 2339, 2339, 2339, 2339, 2339, 2322]);

  check(`class Box<T> {
  value!: T;
}
class Other {
  code!: number;
}
class Base {
  p!: string;
}
class Sub extends Base {
  n!: number;
}
function unpack<T extends Box<string> | Other>(value: T) {
  if (value instanceof Box) {
    const same: T = value;
    const valid: string = value.value;
    const invalid: number = value.value;
    value.code;
  } else {
    const same: T = value;
    value.code.toFixed();
    value.value;
  }
}
function read<T extends Base>(input: T) {
  if (input instanceof Sub) {
    const same: T = input;
    const bad: string = input;
    input.n.toFixed();
  }
}
`, [2322, 2339, 2339, 2322]);

  // Only an asserted receiver can lose its grouping at a statement boundary.
  put('access.mts', `export function access(value: string) {
    (value as string).trim();
    (value satisfies string)["length"];
    (value as string)?.trim();
    (/* keep */ value as string).trim();
    (value).trim();
    (value + value as string).trim();
  }`);
  const emit = (bin, dir) => {
    run(bin, ['--outDir', dir, 'access.mts'], 0);
    return readFileSync(join(cwd, dir, 'access.mjs'), 'utf8').replace(/\s+/g, '');
  };
  const actual = emit(cli, 'out');
  assert.ok(actual.includes('value.trim();value["length"];value?.trim();'), actual);
  assert.ok(actual.includes('/*keep*/value.trim();(value).trim();(value+value).trim();'), actual);
  if (reference) assert.equal(actual, emit(reference, 'reference'));

  console.log('Generic guards, inherited instances and discriminant aliases verified');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
