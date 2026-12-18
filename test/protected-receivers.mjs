import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-protected-receivers-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext'];
function verify(text, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), text);
  const modes = codes.length ? [['--noEmit']] :
    [['--noEmit'], ['--declaration', '--emitDeclarationOnly', '--noEmitOnError']];
  for (const flags of modes) {
    const run = path => check({ path, args: [...args, ...flags], timeout: 10000 }, cwd, 'use.ts').result;
    const actual = run(cli);
    if (reference) assert.deepEqual(actual, run(reference), text);
    assert.deepEqual(actual.diagnostics.map(v => Number(v.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
    assert.equal(actual.status, codes.length ? 2 : 0);
  }
}
try {
  verify(`class Origin {
    protected key = 123;
    protected static enabled = true;
    protected read() { return this.key }
}
type Alias = Local;
class Local extends Origin {
    run<T extends Local>(self: T, peer: Alias, child: Leaf, base: Origin) {
        class Nested {
            read() { return self.key + child.key + peer.key + base["key"]; }
        }
        if (Origin.enabled) return super.read();
        return new Nested().read();
    }
}
class Leaf extends Local {}
function external(this: Local, peer: Leaf) { return peer.key; }`);
  verify(`class Base {protected x!: number; protected static s:number;}
class Mid extends Base { f(root:Base, peer:Branch, child:Sub) {
  root.x; peer.x; child.x; Base.s; root["x"];
  class Nested { m(root:Base) { root.x; child.x; Base.s; }}
}}
class Branch extends Base { }
class Sub extends Mid {}
class Grand extends Mid { protected override x=1; test(g:Mid) {g.x} }
class Third extends Mid { f3(g:Grand){g.x} }`, [2446, 2446, 2446, 2446, 2445]);
  verify(`class Original { protected p = 1; protected static s = 1; }
type Alias = Original;
class Derived extends Original {
    run<T extends Original>(obj: T, base: Alias, peer: Sibling) {
        obj.p; base.p; peer.p = 2;
    }
}
class Sibling extends Original {}
function outside(this: Derived, obj: Original) {
    Original.s;
    obj.p;
}`, [2446, 2446, 2446, 2446, 2445]);
  verify(`class A<T> {protected val!:T}
class B<T> extends A<T> { read<U extends A<number>>(a:A<T>,u:U, other:B<number>) {a.val; u.val; other.val; this.val; }}
function more<U extends B<number>>(this: U, other: A<number>) {other.val; this.val;}`, [2446, 2446, 2446]);
  verify(`class A { protected x = 1 }
class B extends A {}
class C extends A {}
type Tag = {tag:string};
type Both = A & Tag;
function read(this:B, a:A & Tag, b:B & Tag, c: Tag & A, d: Both, e: A & B, f: C & B, g: B | A) {
    a.x; b.x; c.x; d.x; e.x; f.x; g.x;
}`, [2446, 2446, 2446, 2446]);
  verify(`class A { protected x = 1 }
class B extends A {}
class C extends A {}
type WithTag<T> = T & {name:string}
interface IB extends B {n:number}
interface IA extends A {n:number}
function read<T extends WithTag<A>, U extends WithTag<B>>(this:B, a:WithTag<A>, b:WithTag<B>, c:T, d:U, e:IB, f:IA, g:B | C, h:C | A) {
    a.x; b.x; c.x; d.x; e.x; f.x; g.x; h.x;
}`, [2446, 2446, 2446, 2446, 2446]);
  verify(`class A { protected x = 1 }
class B extends A {}
class C extends A {}
class D extends B {}
class E extends B {}
class F extends B { protected override x = 1 }
function read(this:B, a:B | D, b:D | E, c:A | B, d:B | F, e:A & {tag: number}, f: A & B) {
    a.x; b.x; c.x; d.x; e.x; f.x;
}`, [2446, 2446, 2446, 2339, 2446]);
  verify(`class A { protected x = 1; protected static s=1;
  test(a: A | B, b: A | C, c: A | undefined) {a.x; b.x; c?.x}
}
class B extends A {}
class C extends A {}
function read(a: A | B, b: A | C, c: A | undefined) {a.x; b.x; c?.x}
function extra(this:B, a: B | undefined, b: B | null, c: A | undefined) {a?.x;b?.x;c?.x}`, [2446, 2446, 2445, 2445, 2445, 2446]);
  console.log('Protected access through nested classes, aliases, constraints and explicit receivers passed');
} finally { rmSync(cwd, { recursive: true, force: true }); }
