import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-context-bindings-'));

function verify(source, codes = []) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const args = ['--ignoreConfig', '--noEmit', '--strict', '--module', 'esnext', '--target', 'esnext'];
  const run = path => check({path, args}, cwd, 'case.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
}

try {
  const callbacks = `type Items = [{}, ...{}[]];
type Handle<Args extends Items> = (...args: Args) => void;
type Bus<Args extends Items> = { on: Handle<Args> };
declare function bus<Args extends Items>(on: Handle<Args>): Bus<Args>;
declare function register(listener: Bus<[string, boolean]>): void;
register(bus(name => name.length));
register(bus((name, done) => done && name.length));
const valid: Handle<[string, boolean]> = (name: string) => name.length;`;
  verify(callbacks);
  verify(callbacks + `
const wrong: Handle<[string, boolean]> = (name: number) => name;
register(bus((name, done) => done.missing));
register(bus((name, done) => name.missing));`, [2322, 2339, 2339]);

  const args = `declare function capture<T extends unknown[]>(callback: (...args: T) => void): T;
declare function dispatch<T extends unknown[]>(callback: (...args: T) => void, ...args: T): void;
const packed = capture((a: string, b?: number) => {});
const first: string = packed[0];
const maybe: number | undefined = packed[1];
const variadic = capture((a: string, ...bs: number[]) => {});
const third: number = variadic[2];
const empty: [] = capture(() => {});
dispatch((n: number, done: void) => {}, 1);
dispatch((n: number, done: string) => {}, 1, "x");`;
  verify(args);
  verify(args + `
dispatch((n: number, done: string) => {}, 1);
dispatch((n: number, done: string) => {}, 1, 2);
dispatch((n: number, done: string) => {}, 1, "x", false);
const invalid: number = packed[0];
const second: number = packed[1];`, [2554, 2345, 2554, 2322, 2322]);

  const gen = `type Task<T> = { readonly body: T };
type Lookup = { find: (key: number) => string };
declare function build<T>(f: () => Generator<never, T>): Task<T>;
declare function add<T extends Lookup>(task: Task<T>): T;
const result = add(build(function*() { return { find: key => key.toFixed(), extra: true }; }));
const good: boolean = result.extra;
const text: string = result.find(1);`;
  for (const generator of [true, false]) {
    const source = generator ? gen : gen.replace('Generator<never, T>', 'T').replace('function*', 'function');
    verify(source);
    verify(source + `
const bad: string = result.extra;
const wrong: number = result.find(1);
result.find(false);`, [2322, 2322, 2345]);
  }
  verify(gen + `
add(build(function*() { return { find: key => key.missing }; }));
add(build(function*() { return { find: key => key }; }));
add(build(function*() { return { find: (key: boolean) => String(key) }; }));`, [2339, 2345, 2345]);

  const defaults = `declare function capture<T>(source: T): T;
const {convert = (value: string) => value.length} = capture({convert: value => value.charAt, extra: true});
const {convert: direct = (value: string) => value.length} = {convert: value => value.trim()};
const {convert: explicit = (value: string) => value.length} = capture({convert: (value: boolean) => !value});
const {group:{convert: nested = (value: number) => value}} = capture({group: {convert: value => value.toFixed()}});`;
  verify(defaults);
  verify(defaults + `
const {convert: bad = (value: number) => value} = capture({convert: value => value.missing});
const {convert: absent = (value: number) => value} = capture({extra: true});
const {fn = (v: string) => v} = capture({fn: v => v, extra: arg => arg});
const invalid: number = fn("ok");`, [2339, 2339, 7006, 2322]);

  console.log('Contextual callback parameters, variadic tuples and arity checked');
} finally {
  rmSync(cwd, {recursive: true, force: true});
}
