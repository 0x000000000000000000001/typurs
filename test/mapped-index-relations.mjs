import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-mapped-index-relations-'));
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
    'function read<A extends string>(x:{[P in A]: number | undefined}, k:A) {',
    '  const n:number = x[k]!;',
    '  const unsound:number = x[k];',
    '  const t:string = x[k]!;',
    '  const other = x["a"];',
    '  x[k] = 4;',
    '  x[k] = "str";',
    '}',
    'function sub<A extends string,K extends A>(x:{[P in A]?: P},k:K,a:A) {',
    '  const n:K = x[k]!;',
    '  const other:A = x[k]!;',
    '  const bad:number = x[a]!;',
    '  const loose = x[k];',
    '}',
    'function unrelated<A extends string,B extends string>(x:{[P in A]: P},k:B) { const n:A = x[k]; }',
    'function renamed<A extends string>(x:{[P in A as `p${P}`]: P},k:A) { const n:A = x[k]; }',
    'function numberIndex<K extends number>(x:{ [P in K]: boolean }, k:K) { const b:boolean = x[k]; }',
    'function symbolIndex<K extends symbol>(x:{ [P in K]: number }, k:K) { const n:number = x[k]; }'
  ].join('\n'), [2322, 2322, 7053, 2322, 2322, 2536, 2536]);

  verify([
    'type Row<A extends PropertyKey> = {[P in A]: P};',
    'function self<A extends string>(x:Row<A>, k:A) {',
    '  const n:A = x[k];',
    '  const y:number = x[k];',
    '  const idx:Row<A>[A] = k;',
    '  const nope:Row<A>[A] = 123;',
    '  const broad = x["all"];',
    '}',
    'function records<K extends string>(x:Record<K,string>, key:K) {',
    '  const s:string = x[key];',
    '  const n:number = x[key];',
    '  const typed: Record<K,string>[K] = "";',
    '  const bad: Record<K,string>[K] = 4;',
    '}',
    'function wr<K extends string, U extends K>(x:{readonly [P in K]: P}, a:K, b:U) {',
    '  x[a] = a;',
    '  x[b] = b;',
    '  x[a] = "x";',
    '  x["foo"] = "foo";',
    '  const ok:K = x[a];',
    '  const sub:U = x[b];',
    '}'
  ].join('\n'), [2322, 2322, 7053, 2322, 2322, 2542, 2542, 2322, 2542, 7053]);

  verify([
    'type Values<T> = {[P in keyof T]: T[keyof T]};',
    'type Copy<T> = {[P in keyof T]: T[P]};',
    'function project<T>(arg:T) {',
    '  const a: Values<T> = arg;',
    '  const b: Copy<T> = arg;',
    '  const c: { readonly [K in keyof T]?: T[keyof T] } = arg;',
    '  const d: { [K in keyof T]-?: T[K] } = arg;',
    '  const e: { [K in keyof T]: T[K] | null } = arg;',
    '  const f: { [K in keyof T]: unknown } = arg;',
    '  const g: { [K in keyof T]: number } = arg;',
    '  const h: { [K in keyof T]: never } = arg;',
    '  const i: { [K in keyof T]: T } = arg;',
    '  const j: { [K in keyof T as K]: T[K] } = arg;',
    '  const l: { [K in keyof T as "one"]: T[K] } = arg;',
    '}',
    'function constrained<T extends Record<string,number>>(arg:T) {',
    '  const a: { [K in keyof T]: number } = arg;',
    '  const b: { [K in keyof T]: string } = arg;',
    '  const c: { [K in keyof T]: number | boolean } = arg;',
    '}',
    'function compare<T,U>(a:T,b:U, copy:Copy<T>, values:Values<T>) {',
    '  const x: Values<U> = a;',
    '  const y: T = copy;',
    '  const z: T = values;',
    '  const k: Values<T> = copy;',
    '  const reverse: Copy<T> = values;',
    '}'
  ].join('\n'), [2322, 2322, 2322, 2322, 2322, 2322, 2322, 2322, 2322]);

  verify([
    'type A = { x:string, y:number };',
    'type Keys<T> = Exclude<keyof T, "x">;',
    'type Data<T> = Record<Keys<T>, boolean>;',
    'type Mapped<T> = { readonly [P in keyof T]?: T[P] };',
    'type Selected<T> = { [P in Keys<T>]: T[P] };',
    'type Local<T> = Record<Extract<keyof T,"y"|"z">,string>;',
    'function test<T extends A>(d:Data<T>, s:Selected<T>, r:Mapped<T>, local:Local<T>) {',
    '  const ok:boolean = d.y;',
    '  const bad:number = d.y;',
    '  const absent = d.x;',
    '  const unknown = d.m;',
    '  const value:number = s.y;',
    '  const wrong:boolean = s.y;',
    '  const removed = s.x;',
    '  const lookup = s["y"];',
    '  const y:number|undefined = r.y;',
    '  const missing:number = r.y;',
    '  const notHere = r.a;',
    '  r.y = 42;',
    '  const yes:string = local.y;',
    '  const no = local.z;',
    '  const also = local.x;',
    '}',
    'function optional<A extends string>(x: {[P in A]?: string}, k:A) {',
    '  if (x[k] !== undefined) { const s:string = x[k]; const n:number = x[k]; }',
    '  x[k] = undefined;',
    '  x[k] = 123;',
    '}',
    'function read<T extends object, K extends keyof T>(m: {[P in keyof T]: T[P]}, key:K):T[K] { return m[key]; }'
  ].join('\n'), [2322, 2339, 2339, 2322, 2339, 2322, 2339, 2540, 2339, 2339, 2322, 2322]);

  verify([
    'function mixed<T extends Record<string,string>>(o:Record<keyof T|"knownLiteralKey",number>, k:string) {',
    '  const x = o.a;',
    '  const w = o.unknownLiteralKey;',
    '  const y = o["foo"];',
    '  const z = o[k];',
    '  o.a = 3;',
    '  o.unknownLiteralKey = 3;',
    '  o["foo"] = 3;',
    '  o[k] = 3;',
    '  o.knownLiteralKey = 4;',
    '}',
    'function ref<T extends {a:string}>(obj:Record<keyof T,boolean>) {',
    '  obj.a = true;',
    '  obj.a = 1;',
    '  obj["a"] = true;',
    '  obj["a"] = 1;',
    '  obj.b = true;',
    '}'
  ].join('\n'), [2339, 2551, 2862, 2862, 2322, 2322, 2339]);

  verify([
    'type Identity<T> = {[P in keyof T as P]: T[P]};',
    'type Mutable<T> = {-readonly [P in keyof T as P]: T[P]};',
    'type Frozen<T> = {readonly [P in keyof T as P]: T[P]};',
    'type Other<T> = {[P in keyof T as P]: number};',
    'declare const id:Identity<number[]>;',
    'const ints:number[] = id;',
    'const strings:string[] = id;',
    'const len:number = id.length;',
    'const first:number = id[0];',
    'declare const frozen: Frozen<number[]>;',
    'const readonly:readonly number[] = frozen;',
    'const readwrite:number[] = frozen;',
    'frozen[0] = 123;',
    'declare const pair:Identity<[number,string]>;',
    'const tuple:[number,string] = pair;',
    'const zero:number = pair[0];',
    'const one:string = pair[1];',
    'declare const other:Other<number[]>;',
    'const bad:number[] = other;'
  ].join('\n'), [2322, 2542, 2322]);

  verify([
    'type Uniform = { a:string, b:string };',
    'type Different = { a:string, b:number };',
    'type Optional = { a?:string, b:string };',
    'type Inter = { a:string } & { b:string };',
    'type Narrow = { a:"hi", b:string };',
    'type Overlap = { a:"x"|"z", b:"x"|"y" };',
    'type Key = "a" | "b";',
    'function assign<K extends Key>(value:string, n:number, literal:"hi") {',
    '  const x:Uniform[K] = value;',
    '  const y:Uniform[K] = n;',
    '  const z:Inter[K] = value;',
    '  const w:Inter[K] = n;',
    '  const u:Different[K] = value;',
    '  const v:Different[K] = n;',
    '  const r:Optional[K] = value;',
    '  const t:Optional[K] = undefined;',
    '  const a:Narrow[K] = value;',
    '  const b:Narrow[K] = literal;',
    '  const e:Overlap[K] = "x";',
    '  const f:Overlap[K] = "z";',
    '}',
    'function subset<K extends "a">(s:string,n:number) {',
    '  const a:Different[K] = s;',
    '  const b:Different[K] = n;',
    '}'
  ].join('\n'), [2322, 2322, 2322, 2322, 2322, 2322, 2322, 2322]);

  verify([
    'type Keys<T extends unknown[]> = {[P in keyof T as P]: T[P]};',
    'type Numbers = Keys<number[]>;',
    'type Next = Numbers;',
    'declare function consume(x:unknown[]):void;',
    'declare const ns: Numbers;',
    'declare const other:Next;',
    'consume(ns);',
    'consume(other);',
    'const bad:string[] = other;',
    'type Normalized<T extends unknown[]> = { [K in keyof T as K]?: T[K] };',
    'declare const maybe: Normalized<number[]>;',
    'consume(maybe);'
  ].join('\n'), [2322, 2345]);

  verify([
    'enum Kind { A="item", B="b" }',
    'enum Sub { A="item", C="c" }',
    'type Domains = Kind | Sub;',
    'type Values = { [K in Domains]: { keys: K[] } };',
    'const ok: Values = { item: {keys:[Kind.A,Sub.A]}, b:{keys:[Kind.B]}, c:{keys:[Sub.C]} };',
    'const bad: Values = { item: {keys:[Kind.A,Sub.C]}, b:{keys:[Kind.B]}, c:{keys:[Sub.C]} };',
    'type Same = { readonly [K in 1 | "1"]?: K[] };',
    'const pair:Same = {1:[1,"1"]};',
    'const invalid:Same = {1:[2]};',
    'pair[1] = [];',
    'type Literal = "x" | "y";',
    'type Other = "z" | "w";',
    'type UnionKeys = { [K in Literal | Other]: K[] };',
    'const good:UnionKeys = { x:["x"], y:["y"], z:["z"], w:["w"] };',
    'const badKey:UnionKeys = { x:["y"], y:["y"], z:["z"], w:["w"] };'
  ].join('\n'), [2322, 2322, 2540, 2322]);

  console.log('Mapped constraints, filtered keys and indexed reads passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
