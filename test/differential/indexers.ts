interface Entry { label: string; done?: boolean }
function read<T extends object, K extends keyof T>(o:T, k:K):T[K] { return o[k]; }
const text = read({a: "yes", n: 1}, "a");
const err = read({a: "yes"}, "b");
const bad: number = text;
type Key = keyof Entry;
const k: Key = "oops";
type Value = Entry["label"];
const n: Value = 1;
type Invalid = Entry["oops"];
type Wrong = Entry[{}];
interface Options { [option: string]: number }
const good: Options = { retries: 3, n: 2 };
const no: Options = { invalid: false };
const a: string = good.retries;
declare const name: string;
const b: number = good[name];
interface Conflict { [id:string]: string; size: number }
type Unknown = { [name: boolean]: string };
type InvalidIndex<T,U> = T[U];
type Identity<T extends object> = T;
type Oops = Identity<false>;
