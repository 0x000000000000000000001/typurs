import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-contextual-recursion-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
function verify(text, codes = [], globals = '') {
  put('use.ts', text);
  const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
    '--skipLibCheck', '--moduleDetection', 'legacy', '--noEmit'];
  if (globals) {
    put('globals.d.ts', globals);
    args.push('globals.d.ts');
  }
  const run = path => check({ path, args: globals && path === reference ? ['--noLib', ...args] : args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}
try {
  const functions = `
declare function keep<T>(callback: T): T;
declare function select<A, B>(owner: A, next: B): B;
declare const registry: { save<F extends Function>(run: F, key?: string): F };
`;
  verify(functions + `
const countdown = registry.save(function (n) {
  return n > 0 ? countdown(n - 1) + 1 : 0;
}, "count");
const arrow = keep((n: number) => n + arrow(n - 1));
const named = select(false, function visit(x: number) {
  return x ? named(x - 1) : 0;
});
const indirect = keep((n: number) => { const result = indirect(n); return result + 1; });
`, [7024, 7006, 7024, 7023, 7024, 7022]);
  verify(functions + `
const annotated = keep((x: number): number => x ? annotated(x - 1) : 0);
const contextual: () => number = registry.save(() => contextual());
const shadowed = keep((shadowed: () => number) => shadowed());
const scoped = select("", () => { const scoped = () => 1; return scoped(); });
const unused = keep(() => { unused(); return 2; });
const discarded = keep(() => void discarded());
const nested = keep(() => () => nested());
const value = keep(() => value);
const tail = keep(function () { return tail(); });
`);
  verify(functions + `
const masked = keep(masked => 1 + masked());
const recurse = keep(value => 1 + recurse(value));
`, [7006, 7006, 7024]);
  const library = `
declare namespace Collections {
  interface Sequence<T> { inspect(fn: (x: T) => void): Sequence<T>; }
  interface List<T> extends Sequence<T[]> {
    inspect(fn: (xs: T[]) => void): List<T>;
    project<U>(fn: (x: T) => U): List<U>;
    first: T;
  }
  interface Sorted<T> extends List<T> { compare(x: T, y: T): number; }
}
declare const values: Collections.Sorted<number>;
`;
  verify(library + `
const numberResult: number = values.inspect(xs => {}).first;
const result: string = values.inspect(xs => {}).project(x => x.toString()).first;
`);
  verify(library + `
const wrong: string = values.inspect(xs => {}).first;
values.inspect(xs => {}).project(x => x.missing);
`, [2322, 2339]);
  // Global declarations narrow the built-in buffer type. TypeScript gets
  // a complete minimal library so its standard library cannot mask the case.
  const globals = `
interface Array<T> {}
interface Boolean {}
interface CallableFunction {}
interface Function {}
interface IArguments {}
interface NewableFunction {}
interface Number {}
interface Object {}
interface RegExp {}
interface String {}
interface ArrayBuffer { byteLength: number; }
interface Uint8Array { buffer: ArrayBuffer; byteOffset: number; byteLength: number; }
interface DataView { getFloat32(offset: number): number; }
declare const DataView: { new(buffer: ArrayBuffer, offset?: number, length?: number): DataView };
`;
  const reader = `
export function read(input: Uint8Array): number {
  const view = new DataView(input.buffer, input.byteOffset, input.byteLength);
  return view.getFloat32(0);
}
`;
  verify(reader, [], globals);
  verify(reader + `
declare const bytes: Uint8Array;
new DataView(bytes.byteLength);
const wrong: string = read(bytes);
`, [2345, 2322], globals);
  // An imported alias may shadow an augmented global. Its own overloads
  // must still win over signatures inherited from the base interface.
  put('custom.ts', `
export interface Base<T> { select(x: number): Base<T> }
export interface List<T> extends Base<T[]> {
  select(x: number): List<T>;
  select(x: string): T;
  first: T;
}
`);
  verify(`
import type { List as Uint8Array } from "./custom";
declare const custom: Uint8Array<boolean>;
const one: boolean = custom.select(1).first;
const two: boolean = custom.select("key");
const wrong: string = custom.select(1).first;
const alsoWrong: string = custom.select("key");
`, [2322, 2322], globals);
  console.log('Generic callbacks and inherited library members match TypeScript.');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
