interface Entry { name: string; }
interface Box<T extends Entry = Entry> { item: T }
type Numbered<T extends number = 1> = { n: T };
function read<T extends Entry>(a:T): string { return a.name; }
const a = read({name: "ok", id: 1});
const b = read({name: 42});
const c = read(3);
const d = read<number>(3);
const e: Box<number> = {item: 42};
const f: Numbered<string> = {n:"foo"};
type Pair<A, B = A> = {left:A, right:B};
const g: Pair = {left:1,right:2};
const h: Pair<number> = {left: 1,right: "x"};
type BadDefault<T extends number = string> = T;
function back<A extends B, B extends A>(a:A,b:B) {}
function invalid<T = string,U>(v:U) {}
class Wrap<T extends Entry> { value:T; constructor(x:T){this.value=x} get():string {return this.value.name} }
const j = new Wrap(0);
const k = new Wrap<number>(42);
