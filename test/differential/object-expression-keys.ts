const suffix = "tag";
declare function key(): "count";
const literal = {
  [key()]: 3,
  ["name" + suffix]: 42,
  [Symbol()]() { return 3; }
};
const count: number = literal.count;
const callbacks: { [key: number]: (s: string) => number } = {
  [1 + 1](s) { return s.length; },
  [+"4"]: s => s.length
};
function make<T>(keyOf: () => string) {
  return { [keyOf()]<U>(first: T, second: U): U { return second; } };
}
const result: string = make<number>(() => "value").value(1, "x");
