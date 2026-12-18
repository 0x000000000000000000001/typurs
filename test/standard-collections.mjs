import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-standard-collections-'));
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
  verify(`type Entry = readonly [number, string];
declare const entries: Iterable<Entry> | null | undefined;
declare const values: readonly Entry[] | null;
declare const numbers: Iterable<number> | undefined;
const byKey = new Map(entries);
const copy: Map<number, string> = new Map(values);
const x: string | undefined = byKey.get(1);
const y: Set<number> = new Set(numbers);
const copied = new Map(byKey);
const explicit = new Map<number, string>(entries);
const fromString: Set<string> = new Set("abc");`);

  verify(`declare const entries: Iterable<readonly [number, string]> | null;
const m = new Map(entries);
m.get("x");
const wrong: number = m.get(1)!;
declare const numbers: Iterable<number> | undefined;
new Set(numbers).has("x");
new Map<string, number>(entries);`, [2345, 2322, 2345, 2769]);

  verify(`const empty = new Map();
const permissive: string = empty.get(1);
const a: string = new Map(null).get("x");
const b: string = new Map([]).get("x");
new Map<string>();
new Map<string>([]);`, [2322, 2322, 2743, 2743]);

  verify(`const entries = [["a", 1], ["b", 2]] as const;
const m = new Map(entries);
const value: 1 | 2 | undefined = m.get("a");
m.set("b", 1);
const direct = new Map([["a", 1] as const, ["b", 2] as const]);
direct.set("a", 2);
direct.set("a", 3);
m.get("missing");`, [2345, 2345]);

  verify(`declare const left: {x:string}; declare const right: {y:number};
new Map([["a",left],["b",right]]);
new Map([[left,1],[right,2]]);`, [2769, 2769]);

  verify(`const m = new Map([["a",{x:1}],["b",{y:2}]]);
m.get("a")?.x;
m.get("b")?.y;
const x: number | undefined = m.get("a")?.x;
const nested = new Map([["a",{x:1}],["b",{y:2}]] as const);
const y: 2 | undefined = nested.get("b")?.y;`);

  verify(`const m = new Map([["a",{x:1}],["b",{y:2}]]);
const missing: number = m.get("a")!.x;
m.set("x",{x:1,y:2});
const keys = new Map([[{x:1},true],[{y:2},false]]);
keys.get({x:1});
keys.get({y:1});
keys.get({x:1,y:2});`, [2322, 2345, 2345]);

  verify(`new Map([["x"]]);
new Map([1, 2]);
new Map([["x", 1, true]]);
declare const pairs: (readonly [string, number])[];
const map = new Map([...pairs]);
map.get(false);`, [2769, 2769, 2769, 2769, 2345]);

  verify(`declare const nextOnly: Iterator<readonly [number, string]>;
declare const mixed: Iterable<[number, string]> | false;
new Map(nextOnly);
new Set(nextOnly);
new Map(mixed);
new Map([["x", 1], ["y", false]]);
new Map<string, number>([["x", false]]);`, [2769, 2769, 2769, 2769, 2769]);

  verify(`const key = { id: 1 };
const entries = [[key, 1], [key, 2]] as const;
const cache = new WeakMap(entries);
const hit: 1 | 2 | undefined = cache.get(key);
const removed: boolean = cache.set(key, 1).delete(key);
const weak = new WeakMap();
weak.set({}, "ok").set(Symbol(), "ok");
const keys = new WeakSet<WeakKey>();
keys.add(key).add(Symbol());
const seen: boolean = keys.has(key);
declare const pairs: Iterable<readonly [object, number]> | null;
const another: WeakMap<object, number> = new WeakMap(pairs);
new WeakSet(null);
declare const array: readonly object[] | null;
new WeakSet(array);`);

  verify(`type Bad = WeakMap<number, string>;
type Nope = WeakSet<boolean>;
new WeakMap<string, number>();
new WeakSet<number>();
new WeakMap([[1, 2]]);
new WeakSet([false]);
declare const iterable: Iterable<object> | null;
new WeakSet(iterable);`, [2344, 2344, 2344, 2344, 2769, 2769, 2769]);

  verify(`const weak = new WeakMap<object, number>();
weak.get(1);
weak.set({}, "bad");
weak.size;
weak.clear();
const keys = new WeakSet();
keys.has("x");
keys.values();
keys.forEach(() => {});`, [2345, 2345, 2339, 2339, 2345, 2339, 2339]);

  verify(`const matches = [.../x/g[Symbol.matchAll]("x")];
const index: number = matches[0].index;
const input: string = matches[0].input;
const other: RegExpExecArray[] = [..."x".matchAll(/x/g)];
const wrong: string = matches[0].index;
/x/[Symbol.matchAll](123);`, [2322, 2345]);

  verify(`class WeakMap<A> { constructor(x: A) {} read(): number { return 1; } }
class Map { constructor(xs: number) {} }
const local = new WeakMap("local");
const bad: string = local.read();
local.get({});
new Map("x");
declare const Symbol: { readonly matchAll: unique symbol };
/x/[Symbol.matchAll]("x");`, [2322, 2339, 2345, 7053]);

  verify(`type WeakKey = string;
new WeakMap<string, number>();
new WeakMap<object, number>();`, [2344]);

  console.log('Collection constructors, weak keys and RegExp match iterators passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
