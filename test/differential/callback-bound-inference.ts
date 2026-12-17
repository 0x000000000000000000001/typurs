type Formatter<T> = (input: T) => string;
declare function plan<A, F extends Formatter<A>>(format: F, item: A): F;
const label = plan(row => row.code.toUpperCase(), { code: "abc" });
const output: string = label({ code: "x" });
declare function tuple<T extends [(text: string) => number, (i: number) => string]>(parts: T): T;
const steps = tuple([text => text.length, n => n.toFixed()]);
const value: string = steps[1](steps[0]("now"));
declare function list<F extends Array<(text: string) => unknown>>(fns: F): F;
const size: number = list([word => word.length])[0]("coffee");

declare function table<T extends { [K in keyof T]: (text: string) => unknown }>(handlers: T): T;
const tasks = table({ count: text => text.length, lower: text => text.toLowerCase() });
const count: number = tasks.count("hi");
const lower: string = tasks.lower("Hi");
declare function actions<T>(items: T & { [K in keyof T]: (n: number) => unknown }): T;
const action = actions({ print: n => n.toFixed() });
const shown: string = action.print(12);

type Fields = { total: Formatter<number>, other: Formatter<string> };
declare function field<K extends keyof Fields = "total">(format: Fields[K]): void;
field(value => value.toFixed());
field<"other">(text => text.trim());
declare function view<B extends boolean = false>(render: B extends true ? Formatter<number> : Formatter<string>): void;
view(text => text.toUpperCase());
