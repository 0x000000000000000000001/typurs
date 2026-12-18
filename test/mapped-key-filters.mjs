import { withDiagnostics } from './check-diagnostics.mjs';

const setup = `
interface Base { marker: "yes" }
interface Wrap<T> { marker: T }
type Y = "yes"
type N = "no"
type Values = {a: Wrap<Y>, b: Wrap<Y>, x: Wrap<N>, y: Wrap<N>, z: Wrap<Y>}
type Keep<T> = { [K in keyof T as T[K] extends Base ? K : never]: K }
type Drop<T> = { [K in keyof T as T[K] extends Base ? never : K]: K }
`;

withDiagnostics('mapped-key-filters', verify => {
  verify(setup + `
const picked: Keep<Values> = {a:"a", b:"b", z:"z"};
const rest: Drop<Values> = {x:"x", y:"y"};
`);
  verify(setup + `
const picked: Keep<Values> = {a:"a", b:"a", z:"z"};
const rest: Drop<Values> = {x:"x", y:"x"};
`, [2322, 2322]);
  verify(setup + `
declare const picked: Keep<Values>
declare const rest: Drop<Values>
picked.x;
rest.z;
`, [2339, 2339]);
  verify(setup + `
type Selected<T> = { [K in keyof T as T[K] extends Base ? K : never]: K }
declare const picked: Selected<{ left: Wrap<Y>, right: Wrap<Y>, maybe?: Wrap<Y> }>
const good: "right" = picked.right;
picked.maybe;
`, [2339]);
  verify(setup + `
type Match<T> = { [K in keyof T as K extends "a" ? K : never]: T[K] }
declare const onlyA: Match<Values>
const good: Wrap<Y> = onlyA.a;
onlyA.b;
`, [2339]);
  verify(setup + `
type ByKey<T> = { [K in keyof T as T[K] extends K ? K : never]: K }
type A = "a"
declare const keys: ByKey<{ a:A, b:A }>
const good: "a" = keys.a;
keys.b;
`, [2339]);
  // The subject repeats, but the bound depends on the current key.
  verify(`
interface Box<T> { value: T }
type ByName<T> = { [K in keyof T as T[K] extends Box<K> ? K : never]: K };
declare const wrapped: ByName<{ a: Box<"a">, b: Box<"a">, c: Box<"c"> }>;
const left: "a" = wrapped.a;
const right: "c" = wrapped.c;
wrapped.b;
`, [2339]);
  // The same decision preserves each property's name and modifiers.
  verify(`
type PickStrings<T> = { [K in keyof T as T[K] extends string ? K : never]: K };
declare const mixed: PickStrings<{ 10: string, readonly 20: string, 30: number, x?: string }>;
mixed[10] = 10;
const valid: 20 = mixed[20];
mixed[20] = 20;
mixed[30];
mixed.x;
`, [2540, 7053, 2339]);
  // A rename to a constant key can merge contributions from two properties.
  verify(`
type Rename<T> = { [K in keyof T as T[K] extends number ? "a" : never]: K };
declare const remapped: Rename<{ a: number, b: number }>;
const ok: "a" | "b" = remapped.a;
remapped.b;
`, [2339]);
});
