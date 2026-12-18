import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-template-key-relations-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit'];

function verify(source, codes = []) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const run = path => check({ path, args }, cwd, 'case.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  const observed = actual.diagnostics.map(d => Number(d.split(' TS')[1]));
  assert.deepEqual(observed.toSorted(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  verify([
    'type IsNum<S> = S extends `x${number}` ? 1 : 0;',
    'const bad: IsNum<string | `x${number}`> = 1;',
    'const ok: IsNum<string | `x${number}`> = 0;',
    'type IsOne<S> = S extends "x1" ? 1 : 0;',
    'const bad2: IsOne<`x${number}` | "x1"> = 1;',
    'const ok2: IsOne<"x1" | "x2"> = 1;',
    'const ok3: IsOne<`z${number}` | "x1"> = 1;',
    'type S = { [k: `p${string}`]: number };',
    'type D = S[`p${number}`];',
    'type E<T extends number> = S[`p${T}`];',
    'declare const s: S;',
    'declare const k: `p${number}`;',
    'const a: number = s[k];',
    'const b: string = s[k];',
    'type V = { [k: `p${number}`]: string };',
    'type Invalid = V[`p${string}`];',
    'type Other = S[`q${number}`];'
  ].join('\n'), [2322, 2322, 2322, 2538, 2538]);

  verify([
    'type Split<S extends string> = S extends `${infer A}${infer B}` ? [A,B] : never;',
    'const good: Split<"😀ok"> = ["😀", "ok"];',
    'const bad: Split<"😀ok"> = ["\\uD83D", "\\uDE00ok"];',
    'const ascii: Split<"ok"> = ["o","k"];',
    'const high: Split<"\\uD800a"> = ["\\uD800","a"];',
    'const multi: Split<"😀😀"> = ["😀","😀"];',
    'const upper: Capitalize<"𐐨abc"> = "𐐀abc";',
    'const lower: Uncapitalize<"𐐀ABC"> = "𐐨ABC";'
  ].join('\n'), [2322, 2322]);

  verify([
    'type MapName<T> = Capitalize<string & T>;',
    'const keyword: MapName<"hi"> = "Hi";',
    'const invalid: MapName<"hi"> = "ho";',
    'type MapN<T> = Lowercase<T & string>;',
    'const tag: MapN<"FOO" | "BAR" | 1> = "foo";',
    'const badTag: MapN<"FOO" | "BAR" | 1> = "bad";',
    'const neverTag: MapN<42> = "42";',
    'type Keys<T> = { [K in keyof T as `get${Capitalize<K & string>}`]: T[K] };',
    'declare const lib: Keys<{a:string,b:number,2:boolean}>;',
    'const item: string = lib.getA;',
    'const item2: number = lib.getB;',
    'const missed: boolean = lib.get2;',
    'const wrong: string = lib.getB;'
  ].join('\n'), [2322, 2322, 2322, 2339, 2322]);

  verify([
    'declare const indexer: { [k:string]: number };',
    'declare const key: Lowercase<`foo/${string & {brand:1}}`>;',
    'const val: number = indexer[key];',
    'const invalidVal: string = indexer[key];',
    'declare const nkey: `foo/${string}`;',
    'const val2: number = indexer[nkey];',
    'declare const nums: { [k:number]:number };',
    'const invalidKey: number = nums[key];'
  ].join('\n'), [2322, 7015]);

  verify([
    'type Routes = { user: number; admin: string };',
    'declare const get: <S extends "admin" | "user">(route: `:${S}`) => Routes[S];',
    'const eq: <T extends "admin" | "user">(route: `:${T}`) => Routes[T] = get;',
    'const nar: <T extends "admin">(route: `:${T}`) => Routes[T] = get;',
    'const wrong: <T extends "admin" | "user">(route: `/${T}`) => Routes[T] = get;',
    'declare const a:<T>()=>T extends string ? 1 : 0;',
    'const b:<U>()=>U extends string ? 1 : 0 = a;',
    'const c:<U>()=>U extends number ? 1 : 0 = a;',
    'const d:<U>()=>U extends string ? 0 : 1 = a;',
    'declare const f:<T>()=>T extends `${"x" & {k:string}}` ? 1 : 0;',
    'const g:<U>()=>U extends `${"x" & {k:string}}` ? 1 : 0 = f;',
    'const h:<U>()=>U extends `${"y" & {k:string}}` ? 1 : 0 = f;'
  ].join('\n'), [2322, 2322, 2322, 2322]);

  verify([
    'type M = { a: 1; b: 2; foo: 3; fooA: 4; fooB:5; "1": "n" };',
    'type A<K extends "a" | "b"> = M[`${K}`];',
    'type B<K extends "a" | "bad"> = M[`${K}`];',
    'type D<K extends "A"|"B"> = M[`foo${K}`];',
    'type E<K extends "A"|"C"> = M[`foo${K}`];',
    'type F<K extends string> = M[`foo${K}`];',
    'type G = M[`foo${string}`];',
    'type H<K extends "A"|"B"> = M[Lowercase<K>];',
    'type I<K extends "a"|"c"> = M[Lowercase<K>];',
    'type K<N extends 1> = M[`${N}`];',
    'type L<N extends 1|2> = M[`${N}`];'
  ].join('\n'), [2536, 2536, 2536, 2538, 2536, 2536]);

  verify([
    'type Route = { home: { show: string }; files: { load: number } };',
    'type Key<T> = keyof T & string;',
    'declare function send<S extends Key<Route>, E extends Key<Route[S]>>(p: `${S}:${E}`): [S,E];',
    'function forward<A extends Key<Route>, B extends Key<Route[A]>>(a:A, b:B) { const result: [A,B] = send(`${a}:${b}`); }',
    'function wrong<A extends Key<Route>, B extends Key<Route[A]>>(a:A,b:B) { send(`${b}:${a}`); }',
    'function mismatch<A extends Key<Route>, B extends Key<Route[A]>>(a:A,b:B) { send(`${a}/${b}`); }',
    'const home: ["home","show"] = send("home:show");',
    'const files: ["files","load"] = send("files:load");',
    'const cross = send("home:load");',
    'const miss = send("home:missing");'
  ].join('\n'), [2345, 2345, 2345, 2345]);

  verify([
    'declare function parse<N extends number>(n:`n=${N}`): N;',
    'const n:42 = parse("n=42");',
    'const wrong:43 = parse("n=42");',
    'const float: number = parse("n=1.0");',
    'const raw = parse("n=abc");',
    'declare function format<B extends boolean>(n:`b=${B}`): B;',
    'const b: true = format("b=true");',
    'const bw: false = format("b=true");',
    'declare function big<B extends bigint>(n:`big=${B}`): B;',
    'const bn: 10n = big("big=10");',
    'const bn2: 99n = big("big=10");',
    'type Route<T extends string> = `url/${T}`;',
    'declare function alias<S extends string>(x:Route<S>): S;',
    'const aliasGood: "a" = alias("url/a");',
    'const aliasBad: "b" = alias("url/a");'
  ].join('\n'), [2322, 2345, 2322, 2322, 2322]);

  verify([
    'type Num<S> = S extends `p=${infer N extends number}` ? N : "bad";',
    'const n1:Num<"p=12"> = 12;',
    'const n2:Num<"p=12"> = 13;',
    'const n3:Num<"p=1.0"> = 3;',
    'const n4:Num<"p=1e2"> = 0;',
    'const n5:Num<"p=x"> = "bad";',
    'const n6:Num<"p=1e-2"> = "bad";',
    'type Bool<S> = S extends `p=${infer B extends boolean}` ? B : "bad";',
    'const b1:Bool<"p=true"> = true;',
    'const b2:Bool<"p=0"> = false;',
    'type Big<S> = S extends `p=${infer B extends bigint}` ? B : "bad";',
    'const b4:Big<"p=-99"> = -99n;',
    'const b6:Big<"p=0x1"> = 1n;',
    'const b7:Big<"p=0x1"> = 2n;',
    'type Mixed<S> = S extends `p=${infer B extends string | number}` ? B : "bad";',
    'const m1:Mixed<"p=123"> = 123;',
    'const m2:Mixed<"p=123"> = "123";',
    'type Finite<S> = S extends `p=${infer B extends 1 | 2}` ? B : "bad";',
    'const f1:Finite<"p=1"> = 1;',
    'const f2:Finite<"p=1"> = 2;',
    'const f3:Finite<"p=3"> = "bad";'
  ].join('\n'), [2322, 2322, 2322, 2322, 2322]);

  verify([
    'var a:"0"; var a:"0" & `${number}`;',
    'var b:`${number}`; var b:`${number}`|"0";',
    'var c:"abc"; var c:`${number}` & "abc";',
    'var d:`${number}`; var d:`${number}`|"a";',
    'var e:never; var e:`${number}` & "foo";',
    'var f:"25px"; var f:`${number}px` & "25px";',
    'var g:`${number}px`; var g:"25px" | `${number}px`;',
    'var h:`${number}px`; var h:"25%" | `${number}px`;',
    'var i:Uppercase<string>; var i:Uppercase<string> | "A";',
    'var j:"A"; var j:"A" & Uppercase<string>;',
    'var k:"A"; var k:"A" & Lowercase<string>;',
    'var l:never; var l:"A" & Lowercase<string>;',
    'var z:`a${string}`;var z:`a${string}`| "aa" | "ab";',
    'type Size=`${number}px`; var size:Size; var size:"0px" | Size;',
    'var stringOnly:string; var stringOnly:string | `abc${number}`;'
  ].join('\n'), [2403, 2403, 2403, 2403]);

  verify([
    'function compare<T extends string, U extends string>() {',
    '  const base: `p${T}` extends string ? 1 : 0 = 1;',
    '  const self: `p${T}` extends `p${T}` ? 1 : 0 = 1;',
    '  const wider: `p${T}` extends `p${string}` ? 1 : 0 = 1;',
    '  const omitted: `p${T}` extends number ? 1 : 0 = 0;',
    '  const other: `p${T}` extends `q${string}` ? 1 : 0 = 0;',
    '  const wrong: `p${T}` extends string ? 1 : 0 = 0;',
    '  const wrongSelf: `p${T}` extends `p${T}` ? 1 : 0 = 0;',
    '  const union: `p${T | U}` extends string ? 1 : 0 = 1;',
    '  const generic: `p${T}` extends `p${T}` | string ? 1 : 0 = 1;',
    '  const intersection: `p${T}` extends `p${T}` & string ? 1 : 0 = 1;',
    '  const reduced: `p${T | never}` extends `p${T}` ? 1 : 0 = 1;',
    '  const dependent: `p${T}` extends U ? 1 : 0 = 1;',
    '  const deferred: `p${T}` extends `p${T | U}` ? 1 : 0 = 0;',
    '}'
  ].join('\n'), [2322, 2322, 2322, 2322]);

  verify([
    'type Left<S> = S extends `p${infer T extends bigint | number}` ? T : never;',
    'type Right<S> = S extends `p${infer T extends number | bigint}` ? T : never;',
    'type Text<S> = S extends `p${infer T extends number | `${number}`}` ? T : never;',
    'type Upper<S> = S extends `p${infer T extends number | Uppercase<string>}` ? T : never;',
    'const left: Left<"p42"> = 42;',
    'const badLeft: Left<"p42"> = 42n;',
    'const right: Right<"p42"> = 42;',
    'const badRight: Right<"p42"> = 42n;',
    'const stringChoice: Text<"p42"> = "42";',
    'const numericChoice: Text<"p42"> = 42;',
    'const upperChoice: Upper<"p42"> = "42";',
    'const badUpper: Upper<"p42"> = 42;',
    'type NumericText = `${number}`;',
    'declare function parse<T extends number | NumericText>(input:`p${T}`): T;',
    'const parsed: "42" = parse("p42");',
    'const badParsed: 42 = parse("p42");'
  ].join('\n'), [2322, 2322, 2322, 2322, 2322]);

  console.log('Template captures, generic keys and string mappings passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
