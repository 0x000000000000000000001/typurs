type U = { a: number; b?: string };
type Dict<K extends string, V> = Record<K, V>;
const need: Required<U> = { a: 2 };
const maybe: Partial<U> = {};
const selected: Pick<U, "a"> = { a: "1" };
const omitted: Omit<U, "a"> = { a: 1 };
type Wrong = Pick<U, "c">;
const ok2: Dict<"a",string> = { a: "s" };
const bad2: Dict<"a",string> = { a: 2 };
declare function overloaded(): number;
declare function overloaded(a: boolean): string;
const o: ReturnType<typeof overloaded> = 22;
type Op<T extends (...args:any[])=>any> = ReturnType<T>;
const p: Op<typeof overloaded> = 22;
type Q = ReturnType<<T extends number>(x:T)=>T>;
const q: Q = "no";
function f2(x: string): typeof x { return x; }
const t: number = f2("hello");
