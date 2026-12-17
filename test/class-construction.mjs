import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-class-construction-'));
const put = (path, text) => writeFileSync(join(cwd, path), text);

function run(bin, args, expected = 0) {
  const options = ['--strict', '--ignoreConfig', '--target', 'es2022', '--module', 'esnext', '--pretty', 'false'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const output = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, output);
  return [...output.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
}

async function execute(bin, dir) {
  put('repeated.mts', [
    'class Base {}',
    'class Child extends Base {',
    '  constructor(public index: number) { super(); const duplicate = super(); }',
    '}',
  ].join('\n'));
  run(bin, ['--outDir', dir, 'repeated.mts']);
  const repeated = readFileSync(join(cwd, dir, 'repeated.mjs'), 'utf8');
  assert.equal(repeated.match(/this\.index\s*=/g)?.length, 1);
  assert.match(repeated, /duplicate\s*=\s*super\(\)/);
  run(bin, ['--declaration', '--outDir', dir, 'values.mts']);
  const declarations = readFileSync(join(cwd, dir, 'values.d.mts'), 'utf8');
  assert.match(declarations, /readonly first: T;/);
  assert.match(declarations, /protected second: T;/);
  assert.match(declarations, /private count;/);
  assert.match(declarations, /constructor\(first: T, second\?: T, count\?: number\);/);
  assert.doesNotMatch(declarations, /constructor\(value:|convert\(value:|static\s*\{/);
  const { Pair, Derived, Choice, Inherited, Factory, Register } =
    await import(pathToFileURL(join(cwd, dir, 'values.mjs')));
  const base = new Pair('a');
  const derived = new Derived('ok');
  assert.deepEqual(Object.keys(base), ['first', 'second', 'count', 'marker']);
  assert.deepEqual(Object.keys(derived), ['first', 'second', 'count', 'marker', 'label', 'before', 'after']);
  assert.equal(base.next(), 1);
  assert.equal(base.last(), 'a');
  assert.equal(derived.before, undefined);
  assert.equal(derived.after, 'ok');
  assert.equal(derived.last(), 'OK');
  assert.equal(derived.next(), 4);
  assert.equal(new Choice(1).convert('abc'), 3);
  assert.equal(new Inherited('abc').value, 'abc');
  assert.equal(new Factory(17).read(), 17);
  assert.equal(Register.read(), 2);

  put(join(dir, 'consumer.mts'), `
    import { Pair, Derived, Inherited, Factory } from "./values.mjs";
    const p = new Pair("one");
    const result: string = p.last();
    const label: string = new Derived("two").label;
    const value: number = new Factory(1).read();
    const converted: number = new Inherited(2).convert("ok");
  `);
  const args = ['--noEmit', join(dir, 'consumer.mts')];
  run(cli, args);
  if (reference) run(reference, args);
  put(join(dir, 'consumer.mts'), `
    import { Pair, Inherited, Factory } from "./values.mjs";
    const p = new Pair("one");
    p.first = "x";
    p.second;
    p.count;
    new Inherited(false);
    new Inherited(1).convert(false);
    const wrong: number = new Factory("x").read();
  `);
  const actual = run(cli, args, 2);
  assert.deepEqual(actual.map(d => d[2]), [2540, 2445, 2341, 2769, 2769, 2322]);
  if (reference) assert.deepEqual(actual, run(reference, args, 2));
}

try {
  // The prototype supplied by a built-in base must not mask a
  // subclass's fields or eliminate the next branch of an instanceof test.
  put('prototype.mts', `
    declare class Base extends Error { inspect(): string }
    declare class Parent extends Base {}
    declare class Child extends Parent { own: string }
    function classify(x: Error) {
      if (x instanceof Child) return x.own;
      if (x instanceof Parent) return x.message;
      return x;
    }
    Child.prototype.own;
    Child.prototype.inspect();
    Child.prototype.message;
    Child.prototype.unexpected;
  `);
  const prototype = ['--noEmit', 'prototype.mts'];
  const diagnostics = run(cli, prototype, 2);
  assert.deepEqual(diagnostics.map(d => d[2]), [2339]);
  if (reference) assert.deepEqual(diagnostics, run(reference, prototype, 2));

  put('values.mts', `
    export class Pair<T> {
      marker = 0;
      constructor(public readonly first: T, protected second: T = first, private count = 0) {
        "prologue";
        this.marker = count;
      }
      last() { return this.second; }
      next() { return ++this.count; }
    }
    export class Derived extends Pair<string> {
      before: string | undefined = this.peek();
      after: string;
      constructor(readonly label: string) {
        const upper = label.toUpperCase();
        super(upper, upper, (1 + 2));
        this.after = this.label;
      }
      peek(): string | undefined { return this.label; }
    }
    export class Choice {
      constructor(n: number);
      constructor(s: string);
      constructor(public value: number | string | boolean) {}
      convert(n: number): string;
      convert(s: string): number;
      convert(value: number | string | boolean): number | string {
        return typeof value === "string" ? value.length : "ok";
      }
    }
    export class Inherited extends Choice {}
    export const Factory = class Local<T> {
      constructor(public readonly value: T) {}
      read() { return this.value; }
    };
    export class Register {
      static #count = 0;
      static { const first = 1; this.#count = first; }
      static { const first = 2; this.#count = first; }
      static read() { return this.#count; }
    }
  `);
  await execute(cli, 'actual');
  if (reference) await execute(reference, 'reference');
  console.log('Class initialization, overloads, static blocks, class expressions and declaration consumers passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
