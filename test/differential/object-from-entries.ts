const mapValues = <A, B>(o: Record<string, A> | undefined, f: (a: A) => B): Record<string, B> =>
  Object.fromEntries(Object.entries(o ?? {}).map(([k, v]) => [k, f(v)]));
const strings: Record<string, string> = mapValues<number, string>({ age: 42 }, value => value.toFixed());
const toRecord = Object["fromEntries"];
const ints: number = toRecord([["alpha", 1], ["beta", 3]]).alpha;
const map: boolean = toRecord(new Map<number, boolean>())[0];
const sym: boolean = Object.fromEntries([[Symbol(), true], [3, false]]).test;
const fixed: 1 | 3 = Object.fromEntries([["one", 1],["two", 3]] as const).one;
declare const pairs: Iterable<readonly [number, boolean]>;
const fromIterable: boolean = Object.fromEntries(pairs).flag;
declare const loose: (number|string)[][];
const anyValue: boolean = Object.fromEntries(loose).anything;
function shadow(Object: { fromEntries(input: string): number }) {
  const local: number = Object.fromEntries("local");
}
