import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-ambient-bindings-'));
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
  verify(`declare const obj: { val:number, run(n: number): void, alt?: (s:string) => void };
obj.run = function(n) { this.val = n; this.bad; };
obj["run"] = function(n) { this.val = n; this.bad; };
obj.alt ??= function(s) { this.val = s.length; this.bad; };
obj.run &&= function(n) { this.val = n; this.bad; };
obj.run ||= function(n) { this.val = n; this.bad; };
obj.run = n => { this.val = n; };
const existing = function(n: number) { this.val = n; };
obj.run = existing;`, [2339, 2339, 2339, 2339, 2339, 2532, 2683]);

  verify(`interface Counter { n: number; step: (this: {label:string}, n:number) => void; }
declare let c:Counter;
c.step = function(n) { this.label; this.n; };
c.step = function(this: {label:string}, n) { this.label; this.n; };
c.step = function(this:Counter, n) { this.n; this.label; };
c.step = function(n) { const g = () => this.label; function nested() { return this; } };`, [2339, 2339, 2322, 2339, 2683]);

  verify(`Element.prototype.remove ??= function () {
  this.parentNode?.removeChild(this);
  this.missing;
};
const id = self.requestAnimationFrame(time => { const s: string = time; });
window.cancelAnimationFrame(id);
requestAnimationFrame(null);
globalThis.cancelAnimationFrame("wrong");`, [2339, 2322, 2345, 2345]);

  verify(`declare enum E { A = "yes", B = "no" }
declare const key: "A";
declare const obj: { a: 1, e: E.A, r: E };
declare const a = E["A"];
declare const b = E[\`B\`];
declare const c = E[key];
declare const d = E["C"];
declare const e = obj.a;
declare const f = obj["a"];
declare const g = obj.e;
declare const h = obj["e"];
declare const i = obj.r;
declare const j = obj["r"];
declare const k = E[0];`, [1254, 1254, 7053, 1254, 1254, 1254, 7053]);

  verify(`declare enum E { A = "a", B = 2 }
declare namespace N { enum F { K = 1 } }
declare class C {
  readonly a = E["A"];
  readonly b = N.F[\`K\`];
  readonly bad = E[1];
}
declare const a = E["A"];
const ok:E.A = a;
const fail: E.B = a;
declare const z = N.F["K"];
declare const m = E.B;`, [1254, 2322]);

  verify(`const KEY = Symbol();
declare global { interface Promise<T> { [KEY]?: number; tag: string; } }
declare const a: Promise<string>;
a[KEY] = 3;
a[KEY] = "bad";
const x: number = a[KEY];
const s: string = a.tag;`, [2322, 2322]);

  verify(`declare enum E{A=2}
declare const item:{a: E; b: number};
declare const f: () => { a:E };
declare const a=f().a;
declare const b=f()["a"];
declare const c=item["a"];
declare const d=item["b"];
declare const e: number = item["b"];
declare var l = E.A;
declare let m = E["A"];
declare const x=E[-1];`, [1254, 1254, 1039, 1039, 1039, 1254]);

  verify(`const KEY = Symbol();
declare global {interface Item<T> { [KEY]?: T; tag: string; }}
declare const a:Item<number>;
a[KEY] = 3;
a[KEY] = "bad";
const x: number|undefined = a[KEY];
const y: string = a.tag;
const z: number = a.tag;
`, [2322, 2322]);

  verify(`declare const KEY: unique symbol;
declare global {interface Item<T> { [KEY]?: T; tag: string; }}
declare const a:Item<number>;
a[KEY] = 3;
a[KEY] = "bad";
const x: number|undefined = a[KEY];
const y: string = a.tag;
const z: number = a.tag;
`, [2322, 2322]);

  verify(`const KEY = Symbol();
declare global { interface Item { [KEY]: number } }
declare const i:Item;
function read(KEY: string) { return i[KEY]; }
const key = Symbol();
const val = i[key];
const wrong: string = i[KEY];`, [7053, 7053, 2322]);

  verify(`declare namespace N {
  enum F { K = 1, Other = "x" }
  export const a = F["K"];
  export const b = F[\`Other\`];
}
const ok:N.F.K = N.a;
const other:N.F.Other = N.b;`);

  verify(`Element.prototype.remove ??= function () {
  this.parentNode?.removeChild(this);
};
const id = self.requestAnimationFrame(time => { const s: number = time; });
window.cancelAnimationFrame(id);
const service: AnimationFrameProvider = self;
const cb: FrameRequestCallback = n => console.log(n);
const cancel: void = service.cancelAnimationFrame(service.requestAnimationFrame(cb));`);

  verify(`const requestAnimationFrame = (name:string) => name;
const id: string = requestAnimationFrame("test");
const num: number = globalThis.requestAnimationFrame(t => {});
globalThis.cancelAnimationFrame(num);
const bad: string = num;`, [2322]);

  verify(`declare const parent: ParentNode;
declare const el: HTMLDivElement;
const same: HTMLDivElement = parent.removeChild(el);
const child: Node = parent.appendChild(el);
parent.removeChild(1);
parent.childElementCount = 1;`, [2345, 2540]);

  writeFileSync(join(cwd, 'keys.ts'), `export const KEY = Symbol();
declare global { interface Bag<T> { [KEY]?: T } }`);
  verify(`import { KEY } from "./keys";
const other = Symbol();
declare const b:Bag<number>;
b[KEY] = 4;
b[KEY] = "bad";
b[other] = 2;`, [2322, 7053]);

  writeFileSync(join(cwd, 'keys.ts'), `export const KEY = "entry";
declare global { interface Bag<T> { [KEY]?: T } }`);
  verify(`import { KEY } from "./keys";
declare const b:Bag<number>;
b[KEY] = 4;
b[KEY] = "bad";
b.entry = "bad";`, [2322, 2322]);

  console.log('Ambient references, global augmentations and assigned receivers passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
