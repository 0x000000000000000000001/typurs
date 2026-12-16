interface X { [k: string]: number; [k: string]: number; }
type Y = { [k: number]: boolean; [s: string]: string; }
type Z<T extends string> = { [name:T]: number; }
interface W { [id: "a" | "b"]: string; }
type N = { a: 2 }[number]
type A = { x: 1 }[string]
type B = { a: 2 }[true]
type C = { x: number }[0]
type D = { x: number }["a" | "y"]
declare const obj:{hello: string};
const missing = obj["y"];
const wrong = obj[false];
type I = string[][string];
type J<T> = T["abc"];
interface DI { (i:string):number; }
const f: DI = i => i.length;
