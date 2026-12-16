type Box<A> = { value: A };
function echo<T extends string>(x: T): T { return x; }
function access<T extends { value: number }>(x: T): number { return x.value; }
function later<A, B extends A>(a: A, b: B): A { return b; }
const exact: "one" = echo("one");
const n: number = access({ value: 1, tag: "ok" });
const other: number = later<number, 3>(4, 3);
function shadow<T extends string>(input: T) {
  function inner<T extends number>(count: T): T { return count; }
  return inner(2);
}
