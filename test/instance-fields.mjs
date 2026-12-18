import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-instance-fields-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--skipLibCheck',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];
// The wrapper forces a variance comparison when its type arguments
// differ. The compared instance shape can depend on the very field
// whose type is being inferred.
function comparison({ init = 'read(new Box(this)).item.n', annotation = '',
  item = 'Owner<U>', param = 'U', overload = true, extra = '' } = {}) {
  return `
    class Owner<T> {
      n!: number;
      value${annotation} = ${init};
      ${extra}
    }
    declare function read(box: Box<any>): Box<any>;
    ${overload ? 'declare function read(other: object): string;' : ''}
    class Box<${param}> {
      item!: ${item};
      constructor(owner: Owner<U>) {}
    }`;
}

const aliases = Array.from({ length: 72 }, (_, i) =>
  `type Link${i}<V> = Link${i + 1}<V>;`).join('\n');

const cases = [
  [`function capture(undefined: string) {
    class Owner { x = new Later().value; }
    class Later { value = undefined; }
    const ok: string = new Owner().x;
  }`],
  [`class Outer { n = 1; wrap() { return { owner: () => this }; } }
    const n: number = new Outer().wrap().owner().n;`],
  [`class Base { n=1; self(): this {return this;} }
    declare const view: Pick<Base, "self">;
    const n: number = view.self().n;`],
  [`class Base { n=1; self(): this {return this;} }
    declare const view: { saved:Base["self"]; extra:string };
    const n:number = view.saved().n;
    const bad:string = view.saved().extra;`, [2339]],
  ["class A { x = new B().n; } class B { n = 1; }"],
  ["class A { static x = new B(); } class B {}", [2449]],
  ["class A { x = new B().n; } class B { n = 1; } const bad:string = new A().x;", [2322]],
  ["class A { x = new B().n; } class B { readonly n = 1; }"],
  ["class A { x = result; } const result = 42; const bad:string = new A().x;", [2322]],
  ["class A { x = result; } let result:number;", [2454]],
  ["class A { x = result; } let result:number; result = 1;"],
  ["function f() { class A { x = new B(); } class B {} return new A(); }"],
  ["class A { x = E.First; } enum E { First }"],
  ["class A { x = this.y; y = this.x; }", [7022, 2729, 7022]],
  ["class A { x = this.y; y = 1; }", [2729]],
  [comparison(), [7022]],
  [comparison({ overload: false }), [7022]],
  [comparison({ extra: 'also = read(new Box(this)).item.n;' }), [7022]],
  [comparison({ annotation: ': number' })],
  [comparison({ param: 'out U' })],
  [comparison({ item: '{ n: number }' })],
  [comparison({ item: 'Owner<any>' })],
  [comparison({ item: 'Owner<U[]>' })],
  [comparison({ init: 'new Box(this).item.n' })],
  [comparison({ item: 'Alias<U>' }) + ' type Alias<V> = Owner<V>;', [7022]],
  [comparison({ item: 'Link0<U>', init: 'read(new Box(this)).item' }) +
    aliases + ' type Link72<V> = Owner<V>;', [7022]],
  [comparison({ item: 'Alias<U>', init: 'read(new Box(this)).item' }) +
    ' interface Alias<V> { owner: Owner<V> }', [7022]],
  [comparison({ item: 'Alias<U>', init: 'read(new Box(this)).item' }) +
    ' interface Alias<V> { owner: Owner<any> }'],
  [comparison({ item: 'Alias<U>', init: 'read(new Box(this)).item' }) +
    ' interface Alias<V> { nested: Alias<V> }'],
  [comparison({ item: '<U>() => Owner<U>', init: 'read(new Box(this)).item' })],
  [comparison({ init: 'read(new Box(this)) as object' })],
  [comparison({ init: '[read(new Box(this))]', overload: false }), [7022]],
  [comparison({ init: 'read(new Box(this))' }), [7022]],
  [comparison({ init: 'read(new Box(this))', overload: false })],
  [comparison({ init: 'read(new Box<any>(this)).item.n' })],
  [comparison({ init: 'read(new Box<T>(this)).item.n' }), [7022]],
  [comparison({ init: 'read(new Box(null! as Owner<T>)).item.n' }), [7022]],
  [comparison({ init: 'read(null! as Box<string>).item.n' }), [7022]],
  [comparison({ init: 'read(new Box(this)).item', item: '() => Owner<U>' }), [7022]],
  [comparison({ init: 'read(new Box(this)).item', item: '{ nested: Owner<U> }' }), [7022]],
  [comparison({ init: 'read(new Box(this)).item', item: 'Array<Owner<U>>' }), [7022]],
  ["class A<T> { x=f(this); } declare function f(a:A<any>):number;"],
  ["class A<T> { x=f(new B(this)); } declare function f(b:B<any>):number; class B<U> {constructor(public a:A<U>){} }"],
  ["class A<T> { x=f(new B(this)); } declare function f(b:B<any>):number; class B<U> {constructor(a:A<U>){} }"],
  [`class A<T> { value = use(null! as Wrapped<string>).item; }
    type View<U> = Wrapped<U>;
    interface Wrapped<U> { item: A<U> }
    declare function use(arg:View<any>):Wrapped<any>;`, [7022]],
  ["class A {self(){return this;}} function f<T extends A>(x:T){x=x.self()}"],
  ["class A {self():this{return this;}} function f<T extends A>(x:T){x=x.self()}"],
  ["class A {self(){return new A();}} function f<T extends A>(x:T){x=x.self()}", [2322]],
  ["class A<T> { self(){return this;} } function f<T extends A<number>>(x:T){x=x.self()}"],
  ["class A {self(){return this;}} class B extends A {n=1} const b:number=new B().self().n;"],
  ["class A {self(){return this;}} class B extends A {n=1} const b:string=new B().self().n;", [2322]],
  ["class A {self(){return this;}} class B extends A {n=1} const b:number=new B()['self']().n;"],
  ["class A {self(){return this;}} class B extends A { m(){return super.self();} n=1; } const n:number=new B().m().n;"],
  ["class A {self():A{return this;}} class B extends A {n=1} const b:number=new B().self().n;", [2339]],
];

try {
  for (const [source, codes = []] of cases) {
    writeFileSync(join(cwd, 'use.ts'), source);
    const run = path => check({ path, args }, cwd, 'use.ts').result;
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), source);
    assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
    assert.equal(actual.status === 0, codes.length === 0, source);
  }
  console.log(`Checked ${cases.length} instance field and receiver cases.`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
