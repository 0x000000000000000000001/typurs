import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-constraint-heritage-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit'];
function verify(source, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  // Failed concrete constraints can show which properties are absent.
  // Constraints on a type parameter or a union retain the generic error.
  verify(`interface HasA { a: string }
interface Both extends HasA { b: number }
type Check<T extends Both> = T;
type Needs<T extends Both = HasA> = T;
type Missing = Check<HasA>;
type Several = Check<{}>;
type WrongValue = Check<{ a: string, b: string }>;
type Symbolic<T extends HasA> = Check<T>;
type Either = Check<HasA | Both>;
type Compose<T, U extends T> = U;
type Bad = Compose<Both, HasA>;
declare function accept<T extends Both>(obj: T): void;
accept<HasA>({ a: 'ok' });
type Valid = Compose<HasA, Both>;`, [2741, 2741, 2739, 2344, 2344, 2344, 2741, 2741]);
  verify(`type Weak<T extends { id?: number }> = T;
type Other = Weak<{ name: string }>;
type Long<T extends { a: 1, b: 2, c: 3, d: 4, e: 5, f: 6 }> = T;
type Many = Long<{ z: 0 }>;`, [2559, 2740]);

  // A class alias still denotes a class. A derived interface carries
  // its protected origin through both paths in a diamond.
  verify(`class Base { protected x = 1 }
type Named = Base;
interface Left extends Base {}
interface Right extends Base {}
interface Both extends Left, Right {}
class Bad implements Named { protected x = 1 }
class Other implements Left { x = 1 }
class Good extends Base implements Both { public override x = 1 }
class AlsoGood extends Base implements Left { protected override x = 1 }
class Hidden { private x = 1 }
interface Invalid extends Left, Hidden {}
interface Conflict extends Base, AlsoGood {}
interface Public { x: number }
class Child extends Hidden implements Public {}
interface Fixed { readonly x: number }
interface SameType extends Fixed, Public {}`, [2720, 2420, 2320, 2320, 2420, 2320]);
  verify(`class Value { protected x = 1 }
interface First extends Value {}
interface Next extends Value {}
interface Both extends First, Next {}
class Good extends Value implements Both { read() { return this.x; } }
class AlsoGood extends Good implements First { override x = 2 }`);

  // Imported classes have no local declaration site. Preserve their
  // qualified protected origins, including an override in a subclass.
  writeFileSync(join(cwd, 'lib.ts'), `export class A { protected x=1 }
export class P { private y=1 }
export interface IA extends A {}
export interface IP extends P {}
export class D extends A { protected override x=3 }
export class E extends D {}
export interface ID extends D {}`);
  verify(`import {A,IA,P,IP,D,E,ID} from './lib.js';
class Good extends A implements IA {}
class Good2 extends P implements IP {}
class Good3 extends A implements IA { protected override x=2 }
class Good4 extends A implements IA { override x=2 }
class Good5 extends D implements IA {}
class Good6 extends E implements ID {}
class Bad implements A {}
class Bad2 extends A implements ID {}
class Bad3 implements IA { x = 1 }`, [2720, 2420, 2420]);

  // A constructor writes destructured targets after evaluating the
  // source. Reads in default expressions still need definite assignment.
  verify(`class Fields {
    readonly #key: string;
    count: number;
    first: number;
    rest: number[];
    constructor(item: { name?: string, info: { size: number } }, args: number[]) {
        ({ name: this.#key = 'unknown', info: { size: this["count"] } } = item);
        [this.first, ...this.rest] = args;
    }
}`);
  verify(`class Missing {
    x: string;
    y: string;
    constructor(o: { name?: string }) {
        ({ name: this.x = this.y } = o);
    }
}
class Conditional {
    x: string;
    constructor(o: { name: string } | null) {
        if (o) ({ name: this.x } = o);
    }
}`, [2564, 2565, 2564]);

  // Constant control flow suppresses only the unassigned read. Keep
  // the other arm's type and continue checking its other expressions.
  verify(`let n: number;
let s: string;
true ? s : n;
false ? s : n;
(true) ? 1 : n;
!false ? 1 : n;
false && n;
true || n;
true && false ? n : 1;
const mixed: string = true ? 'yes' : n;
false ? absent : 1;
true ? 1 : n;
n;`, [2454, 2454, 2454, 2454, 2322, 2304, 2454]);
  console.log('Generic constraints, non-public heritage, constructor patterns and literal branches passed');
} finally { rmSync(cwd, { recursive: true, force: true }); }
