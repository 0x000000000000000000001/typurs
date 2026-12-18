import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-optional-call-'));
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
  verify(`type Box = { n: number; cb?: (this: { n: number }, value: string) => number };
function target(this: { n: number }, value: string) { return this.n; }
function direct(o: Box) {
  o["cb"] = target;
  o.cb("ok"); o!.cb("ok"); (o.cb)("ok");
  o.cb(false);
  const x: string = o.cb("ok");
  o.cb = undefined;
  o.cb("ok");
}`, [2345, 2322, 2722]);

  verify(`type Box = { cb?: (v: string) => number };
function deep(o: { item?: Box; sure: Box }) {
  typeof o.item!.cb === "function" && o.item!.cb("ok");
  typeof o.item!.cb! === "function" && o.item!.cb("ok");
  if (o.item!.cb) o.item!.cb("ok");
  if (o.item?.cb) o.item.cb("ok");
  if (o.sure.cb) o.sure.cb("ok");
}`);

  // A non-null assertion applies to that read only.
  verify(`type Box = { cb?: (v: string) => number };
function deep(o: { item?: Box }) {
  if (o.item!.cb) o.item.cb("ok");
  o.item!.cb = v => v.length;
  o.item!.cb(false);
  delete o.item!.cb;
  o.item!.cb("ok");
}`, [18048, 2345, 2722]);

  verify(`type Box = { cb?: (x: number) => string };
function both(o: Box, b: boolean) {
  if (b) { o.cb = n => ""; } else { o.cb = n => "ok"; }
  return o.cb(2);
}
function one(o: Box, b: boolean) {
  if (b) o.cb = n => "";
  o.cb(2);
}
function replace(o: { inner: Box }) {
  o.inner.cb = n => "";
  o.inner.cb(2);
  o.inner = {};
  o.inner.cb(2);
}
function shadow(o: Box) {
  { const o: Box = {}; o.cb = n => ""; }
  o.cb(2);
}`, [2722, 2722, 2722]);

  verify(`type F = (v: string) => number;
type Maybe = F | undefined;
function receiver(o: { f?: F, g: F | null, h: F | null | undefined }, f: Maybe) {
  o.f?.("ok"); o.g?.("ok"); o.h?.("ok"); f?.("ok");
  o.f(false); o.g(false); o.h(false); f(false);
  const x: string = o.f("ok");
}`, [2722, 2345, 2721, 2345, 2723, 2345, 2722, 2345, 2322, 2722]);

  verify(`type Union = ((x: number) => string) | ((x: number) => number);
function invoke(o: { fn?: Union }) {
  o.fn(1);
  o.fn(false);
  o["fn"]?.(1);
  o["fn"](false);
  if (o.fn) {
    const x: string | number = o.fn(1);
    const y: string = o.fn(1);
  }
}`, [2722, 2722, 2345, 2722, 2345, 2322]);

  verify(`interface A {}
interface B {}
type Empty = {};
type Source<T> = { ref?: undefined; get: () => void } | { ref: T; get?: undefined };
type Alias<T> = T;
class Marker {}
function named(o: Source<A | B>) { o.ref || o.get(); }
function indirect(o: Source<Alias<A>>) { o.ref || o.get(); }
function instance(o: Source<Marker>) { o.ref || o.get(); }
function anonymous(o: Source<Empty>) { o.ref || o.get(); }
function checkBound<T extends A>(value: T) { if (!value) { const impossible: never = value; } }`, [2722]);

  console.log('Optional calls, receiver guards and assignment flow passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
