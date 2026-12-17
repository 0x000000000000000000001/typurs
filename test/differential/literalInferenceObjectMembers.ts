type Entry<K> = { key: K };
declare function wrap<K extends string>(input: Entry<K>): Entry<K>;
declare function plain<K>(input: Entry<K>): Entry<K>;
declare function combine<K extends string, V>(input: { topic: Entry<K>; payload: V }): [K, V];
declare function pair<K extends string>(a: Entry<K>, b: Entry<K>): K;
declare function bounds<K extends number>(x: { min: K; max: K }): K;
declare function enabled<B extends boolean>(options: { state: B }): B;

const item = wrap({ key: "status" });
const picked: "status" = item.key;
const copy = { [item.key]: 1 };
const count: number = copy.status;
const nested: ["event", string] = combine({ topic: { key: "event" }, payload: "value" });
const keys: "first" | "last" = pair({ key: "first" }, { key: "last" });
const range: -2 | 4 = bounds({ min: -2, max: 4 });
const yes: true = enabled({ state: true });

const fromVariable = { key: "status" };
const widened = wrap(fromVariable);
const explicit = wrap<string>({ key: "status" });
const ordinary = plain({ key: "status" });
const wrong: "other" = item.key;
const a: "status" = widened.key;
const b: "status" = explicit.key;
const c: "status" = ordinary.key;
const d: "first" = keys;
wrap<"ok">({ key: "bad" });

declare function collect<const K>(x: { first: K; last: K }): K;
declare const dynamic: "middle" | "last";
declare const wideKey: string;
const names: "first" | "last" = collect({ first: "first", last: "last" });
const all: "first" | "middle" | "last" = pair({ key: "first" }, { key: dynamic });
const anyKey = pair({ key: "first" }, { key: wideKey });
const narrow: "first" = anyKey;
