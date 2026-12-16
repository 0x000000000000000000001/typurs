var size = 1;
var size = "large";
var size = 2;
const wrong: string = size;
var mixed: boolean | number;
var mixed: boolean;
var pair: { left: number; right?: string };
var pair: { left: number; right: string | undefined };
var anyValue: any;
var anyValue: number;
var apply: <T, U>(p: T, q: U) => T;
var apply: <A, B>(p: B, q: A) => B;
var bounded: <T extends string>(x: T) => T;
var bounded: <T extends number>(x: T) => T;
var callback: (x: number) => string;
var callback: (x: any) => string;
interface Left<T> { next<U>(item: T): Left<U> }
interface Right<V> { next<W>(value: V): Right<W> }
var chain: Left<number>;
var chain: Right<string>;
declare var active: string;
declare var active: boolean;
declare function implicit(arg);
function shadow(parameter: number) {
  var parameter = false;
  { var hoisted = "hi"; }
  var hoisted = 1;
}
var original;
let original;
const later = 1;
var later;
var collision;
class collision {}
class Widget {}
class Widget {}
type Alias = number;
class Alias {}
function duplicate() {}
function duplicate() {}
interface Options<T> { item: T }
interface Options<U> { value: U }
interface Page<T = string> {}
interface Page<T = number> {}
interface Store<T> {}
class Store<Item> {}
var cached: number; var cached: number; let cached;
function outer(condition: boolean) {
  if (condition) { var point = 1; } else { var point = "hi"; }
}
interface Rotate<T, U, V> { data: T; next: Rotate<U, V, T> }
interface Cycle<A, B, C> { data: A; next: Cycle<B, C, A> }
var delayed: Rotate<string, string, boolean>;
var delayed: Cycle<string, string, string>;
