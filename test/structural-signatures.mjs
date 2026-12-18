import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-structural-signatures-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--skipLibCheck',
  '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force', '--noEmit'];
function branch(result, value = 'new Right(a)', left = 'left!:L') {
  return `
    type Choice<L,A> = Left<L,A> | Right<L,A>;
    class Left<L,A> { kind!: 1; ${left}; }
    class Right<L,A> { kind!: 2; left!:L; constructor(readonly value:A){} }
    function make<L,A>(a:A): ${result} { return ${value}; }`;
}

// A cycle of closed declarations advances once per named reference.
// Optionality and an array each introduce another structural comparison.
function cycle(count, optional, array, mismatch = false) {
  function series(name) {
    return Array.from({ length: count }, (_, i) => {
      const bad = mismatch && name === 'B' && i === count - 1;
      return `interface ${name}${i} {
        value: ${bad ? 'number' : 'string'};
        next${optional ? '?' : ''}: ${name}${(i + 1) % count}${array ? '[]' : ''};
      }`;
    }).join('\n');
  }
  return `${series('A')}\n${series('B')}\ndeclare const a:A0; const b:B0=a;`;
}

function siblings(second) {
  return `
    interface L<X> { value:X }
    interface R<T> { value:T }
    interface A { first<T>():L<T>; second<U>():L<U> }
    interface B { first<Y>():R<Y>; ${second} }
    declare const b:B;
    const a:A = b;`;
}

const cases = [
  [`interface L<T> { id:number; value:T }
    interface R<T> { id:number }
    declare const f:<X extends string>()=>L<X>; const t:<Y>()=>R<Y> = f;`],
  [`interface L<T> { id:number }
    interface R<T> { id:number }
    declare const f:<X extends string>()=>L<X>; const t:<Y>()=>R<Y> = f;`],
  [`interface L<T> { id:T }
    interface R<T> { id:T }
    declare const f:<X extends string>()=>L<X>; const t:<Y>()=>R<Y> = f;`, [2322]],
  [`interface L<T,U> { id:T; code:U }
    interface R<T,U> { id:U; code:T }
    declare const f:<X,Y>()=>L<X,Y>; const t:<A,B>()=>R<A,B> = f;`],
  [`interface L<T,U> { id:T; code:U }
    interface R<T,U> { id:T; code:T }
    declare const f:<X,Y>()=>L<X,Y>; const t:<A,B>()=>R<A,B> = f;`],
  [`interface L<T,U> { id:T; code:U }
    interface R<T,U> { id:U; code:T }
    declare const f:<X extends string,Y>()=>L<X,Y>; const t:<A,B>()=>R<A,B> = f;`, [2322]],
  [`type Expand<S extends object> = S extends object ? { [K in keyof S]: S[K] } : never;
    type Schema = Record<string, unknown>;
    class Table<S extends Schema> {
      fields!: S;
      rows<K extends keyof S>():Array<Expand<Pick<S,K>>> { return null!; }
    }
    class View<S extends Schema> extends Table<S> {}
    const make: new <S extends Schema>() => Table<Expand<S>> = View;`],
  [siblings('second<Z>():R<Z>')],
  [siblings('second<Z extends string>():R<Z>'), [2322]],
  [siblings('second<Z>():R<number>'), [2322]],
  [siblings('second<Z>(a:number):R<Z>'), [2322]],
  [branch('Choice<L,A>')],
  [branch('Choice<L,A> | null')],
  [branch('Left<L,A> | Right<L,A>')],
  [branch('Right<L,A> | undefined')],
  [branch('Right<L,A> | Right<number,A>'), [2322]],
  [branch('Left<L,A> | Right<number,A>'), [2322]],
  [branch('Left<L,A> | Right<number,A>', 'new Right(a)', 'other!:L')],
  [branch('Choice<L,A>', 'new Right<number,A>(a)'), [2322]],
  [branch('Choice<L,A>', 'new Right(1)'), [2322]],
  [branch('Choice<L,A>', 'new Right<L,string>(a)'), [2322, 2345]],
  [`class A { f<T extends A>(x:T){} }
    class B { f<U extends B>(x:U){} }
    const a:A = new B();`],
  [`interface A { f<T extends A>(x:T):T }
    interface B { f<U extends B>(x:U):U }
    declare const b:B; const a:A=b;`],
  [`interface A { f<T extends A>(x:T):T }
    interface B { f<U extends B>(x:U):U; more:1 }
    declare const b:B; const a:A=b;`, [2322]],
  [`interface A { f<T extends A>(x:T):void; kind:1 }
    interface B { f<U extends B>(x:U):void; kind:2 }
    declare const b:B; const a:A=b;`, [2322]],
  [`interface A<T> { f<X>(x:X):A<X> }
    interface B<U> { f<Y>(x:Y):B<Y> }
    declare const b:B<string>; const a:A<string> = b;`],
  [`interface Cell<T> { value:T }
    interface Child<T> extends Cell<T> {}
    interface A { f<T extends string>():Cell<T> }
    interface B { f<T extends number>():Child<T> }
    declare const b:B; const a:A=b;`, [2322]],
  [`interface Base<X> { value:X; get<T>():Base<T> }
    interface Sub<X> extends Base<X> { get<U>():Sub<U> }`],
  [`type Value<T> = T extends any ? any : T;
    interface Stream<T> { filter(f:(x:T)=>boolean):Stream<T>; map<U>(f:(x:T)=>U):Stream<U>; step<R extends Value<T>>():Stream<R>; }
    interface Derived<T> extends Stream<T> { map<U>(f:(x:T)=>U):Derived<U>; step<R extends Value<T>>():Derived<R>; }
    class A<T> implements Derived<T> {
      filter(f:(x:T)=>boolean):B<T>{return null!;}
      map<U>(f:(x:T)=>U):B<U>{return null!;}
      step<R extends Value<T>>():B<R>{return null!;}
    }
    class B<T> extends A<T>{}`],
  [cycle(40, true, true)],
  [cycle(65, false, false)],
  [cycle(34, true, true, true), [2322]],
  [cycle(35, true, true, true)],
  [cycle(50, true, false, true), [2322]],
  [cycle(51, true, false, true)],
  [cycle(50, false, true, true), [2322]],
  [cycle(51, false, true, true)],
  [cycle(100, false, false, true), [2322]],
  [cycle(101, false, false, true)],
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
  console.log(`Checked ${cases.length} structural signature cases.`);
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
