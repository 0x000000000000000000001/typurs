const value = { tag: "ok", nested: { count: 3 } };
type Result = typeof value.nested.count;
const x: Result = "oops";
type Err = typeof missing;
type Bad = typeof value.nope;
type Bad2 = typeof Result;
function build(a: string) { return { msg: a }; }
const ok: ReturnType<typeof build> = { msg: "ok" };
const wrong: ReturnType<typeof build> = { msg: 12 };
const key: keyof typeof value = "no";
type Bad3 = ReturnType<number>;
const lookup: Record<"a" | "b", number> = { a: 12 };
type Wrong = Record<boolean,string>;
function f(x: string): typeof x { return 12; }
