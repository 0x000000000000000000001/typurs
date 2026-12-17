declare function wrap<F extends (n: number) => string>(f: F): F;
const formatter = wrap(n => n.toFixed());
formatter("oops");
wrap(n => n.trim());
wrap(n => 1);

declare function select<F extends (s: T) => any, T>(fn: F, value: T): F;
const lengthOf = select(word => word.length, "abc");
const wrong: string = lengthOf("abc");
lengthOf(0);

declare function store<M extends { run: (s: string) => unknown }>(item: M): M;
const stored = store({ more: 4, run: text => text.length });
const badResult: boolean = stored.run("x");
stored.run(true);
store({ run: text => text.nonexistent });

declare function pair<T extends [(n: number) => number]>(x: T): T;
pair([n => n.bad()]);
pair([n => "hello"]);
declare function batch<T extends Array<(s: string) => unknown>>(x: T): T;
const items = batch([s => s.length]);
const wrongItem: string = items[0]("abc");
batch([s => s.unknown()]);

declare function unconstrained<T>(value: T): T;
unconstrained(x => x);
declare function ambiguous<T extends ((x: number) => void) | ((x: string) => void)>(fn: T): T;
ambiguous(x => x);
