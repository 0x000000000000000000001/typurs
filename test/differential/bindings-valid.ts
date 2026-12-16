type Amount = number;
var total: Amount = 0;
var total = 2;
var flags: string | boolean;
var flags: boolean | string | boolean;
var flags: true | string | false;
var pair: { left: number; right?: string };
var pair: { right?: string | undefined; left: Amount };
var apply: <T extends number>(item: T) => T;
var apply: <U extends number>(input: U) => U;
interface Left<T> { next<U>(item: T): Left<U> }
interface Right<V> { next<W>(value: V): Right<W> }
var chain: Left<number>;
var chain: Right<Amount>;
function read(value: number) {
  var value: Amount;
  { var inner = value; }
  { let inner = "local"; }
  return inner;
}
const one: number = read(1);
for (let key of [1, 2]) {
  const key = "inner";
  function nested() { var key = true; return key; }
}
declare var external: string;
declare var external: string;
external = "ok";
declare function overload(): number;
declare function overload(input: string): string;
class Valid { static key = "x"; key = 1; "0" = 1; "0.0" = 2; }
const bag = { "3.0": true, 3: false };
interface Details<T> { value: T }
interface Details<T, U = number> { count: U }
const details: Details<string> = { value: "hi", count: 2 };
class Model { id = 1; }
interface Model { title: string }
const title: string = new Model().title;
function narrowed(input: number | string) {
  if (typeof input === "number") {
    var input: number | string;
  }
}
interface TreeA<T> { value: T; next: TreeA<T[]> }
interface TreeB<U> { value: U; next: TreeB<U[]> }
var growing: TreeA<number>;
var growing: TreeB<number>;
interface Part { value: string }
interface Part { value: string; tag: number }
interface Filter { (input: number): number; (input: string): string }
interface OtherFilter { (item: number): number; (item: string): string }
var filterValue: Filter;
var filterValue: OtherFilter;
var keyed: { [index: string]: number };
var keyed: { [label: string]: number };
var invoke: { (v: number): string };
var invoke: (value: number) => string;
function keys(input: object) {
  for (const key in input) {
    const name: string = key;
  }
}
