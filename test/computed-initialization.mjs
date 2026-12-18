import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-computed-initialization-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
function verify(text, codes = []) {
  put('case.ts', text);
  const args = ['--ignoreConfig', '--pretty', 'false', '--strict',
    '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];
  const evaluate = path => check({ path, args }, cwd, 'case.ts').result;
  const actual = evaluate(cli);
  if (reference) assert.deepEqual(actual, evaluate(reference), text);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  verify(`namespace Names { export const id = Symbol(); }
const field = "count";
class Ready {
  [Names.id]: string;
  [field]: number;
  constructor(enabled: boolean) {
    if (enabled) this[Names.id] = "a";
    else this[Names.id] = "b";
    this.count = 2;
  }
}`);
  verify(`declare const flag: unique symbol;
const alias: typeof flag = flag;
class Holder {
  [flag]: number;
  constructor() {
    console.log(this[alias]);
    this[alias] = 2;
    console.log(this[flag]);
  }
}`, [2565]);
  verify(`const key = Symbol();
const other = Symbol();
class Clash {
  [key]: number;
  constructor(key: typeof other) { this[key] = 1; }
}`, [2564, 7053]);
  verify(`declare const token: unique symbol;
class Shadow {
  [token]: number;
  constructor() { const token = Symbol(); this[token] = 3; }
}`, [2564, 7053]);
  verify(`const flag = Symbol();
class Holder {
  [flag]: string;
  constructor() { this["[flag]"] = "a"; }
}`, [2564, 7053]);
  verify(`const field = "x";
class Maybe {
  [field]: number;
  constructor(flag: boolean) { if (flag) this[field] = 2; }
}`, [2564]);
  verify(`const key = "x";
class Read {
  x: number;
  constructor() { console.log(this[key]); this[key] = 2; }
}`, [2565]);
  verify(`const key = Symbol();
class Mismatch {
  [key]: number;
  constructor() { this[key] = "bad"; }
}`, [2322]);
  verify(`const key = "x";
class Mutable {
  x: number;
  constructor(key: "x") { this[key] = 2; }
}`, [2564]);
  // The initializer can identify a write even when the alias widens to
  // symbol. The index type check still rejects an arbitrary symbol.
  verify(`const key = Symbol();
const alias = key;
class Widened {
  [key]: number;
  constructor() { this[alias] = 2; }
}
class Indirect {
  [key]: number;
  constructor() { const first = key; const second = first; this[second] = 2; }
}`, [7053, 2564, 7053]);
  verify(`const key = Symbol();
const different = Symbol();
class Nested {
  [key]: number;
  constructor(key: typeof different) {
    const local: typeof key = key;
    this[local] = 2;
  }
}`, [2564, 7053]);
  verify(`const key = Symbol();
const preserved: typeof key = key;
class Shadowed {
  [key]: number;
  constructor(key: typeof preserved) { this[key] = 1; }
}`, [2564]);
  verify(`const key = Symbol();
class Block {
  [key]: number;
  constructor() {
    { const key = Symbol(); this[key] = 1; }
    this[key] = 2;
  }
}`, [7053]);
  verify(`enum Field { Count = "count" }
class Counter {
  count: number;
  constructor() { this[Field.Count] = 0; }
}`);
  // A call is not a constant name. Its inferred symbol also fails the
  // index check, while an explicit singleton return is a valid index.
  verify(`const key = Symbol();
const inferred = () => key;
const annotated = (): typeof key => key;
class ByCall {
  [key]: number;
  constructor() { this[inferred()] = 1; }
}
class ByAnnotation {
  [key]: number;
  constructor() { this[annotated()] = 1; }
}`, [2564, 7053, 2564]);
  verify(`const key = Symbol();
const other = Symbol();
function single() { return key; }
const repeated = (flag: boolean) => { if (flag) return key; return key; };
const choose = (flag: boolean) => flag ? key : other;
const sometimes = (flag: boolean) => { if (flag) return key; };
const annotated: () => typeof key = () => key;
const a: typeof key = single();
const b: typeof key = repeated(true);
const c: typeof key | typeof other = choose(false);
const d: typeof key | undefined = sometimes(false);
const e: typeof key = annotated();`, [2322, 2322]);
  verify(`const key = Symbol();
declare function fromKey<T extends symbol>(make: () => T): T;
const a: typeof key = fromKey(() => key);
const b: typeof key = fromKey((): symbol => key);`, [2322]);
  put('keys.ts', 'export const token = Symbol();');
  verify(`import { token as renamed } from "./keys.js";
class Imported {
  [renamed]: boolean;
  constructor() { this[renamed] = true; }
}`);
  console.log('Computed field initialization checks passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
