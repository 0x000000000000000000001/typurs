type Alias = { a: string; b:number; c?:boolean };
interface Open { a: number }
interface Dictionary { [key:string]: boolean; ok:boolean }
interface Numerics { [key:number]: number }
interface List { [key:number]: number; length:number }
class C { private n = 2; name = "name"; }
declare const alias: Alias;
declare const iface: Open;
declare const dict: Dictionary;
declare const num: Numerics;
declare const list: List;
declare const attrs: Record<string, string>;
const fromAlias: number[] = Object.values(alias);
const fromOpen: boolean[] = Object.values(iface);
const fromIndex: number[] = Object.values(dict);
const fromClass: boolean[] = Object.values(new C());
const fromNum: boolean[] = Object.values(num);
const fromList: boolean[] = Object.values(list);
const fromRecord: number[] = Object.values(attrs);
const fromString: number[] = Object.values("abc");
const fromArray: number[] = Object.values(["a", "b"]);
const pair: [string, string][] = Object.entries(attrs);
const pairs = Object.entries(attrs).map(([name,value]) => ({ name, value }));
const bad: number = pairs[0].value;
const get = Object.entries;
const aliasBad: number = get(attrs)[0][1];
const keys: number[] = Object.keys({ foo: 2 });
const read: boolean = Object["entries"](attrs)[0][1];
const partial: number[] = Object.values({ a: true, b: 2 });
const tuple = Object.values([1,"a"] as const);
const valid: (1|"a")[] = tuple;
const wrong: string[] = tuple;
const copy = Object.assign({ title: "book" }, { id: 3 }, { valid: true });
const id: number = copy.id;
const badTitle: number = copy.title;
const badValid: string = copy.valid;
function local(Object: { keys(input: string): number }) {
  const count: number = Object.keys("x");
  const notGlobal: string[] = Object.keys("x");
}
