import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('conditional-structures', verify => {
  verify(`type Header<K> = K extends unknown ? { size: number } : unknown;
    const packet = <K,>(data: K): Header<K> & { data: K } => {
      return { size: 1, data };
    };
    function reversed<K>(data: K): { data: K } & Header<K> {
      return { size: 1, data };
    }`);

  verify(`type Header<T> = T extends unknown ? { size: number } : never;
    function bad<T>(x: T): Header<T> & { x: T } { return { size: "1", x }; }
    function missing<T>(x: T): Header<T> & { x: T } { return { x }; }
    function data<T>(x: T): Header<T> & { x: T } { return { size: 1, x: "x" }; }
    function absent<T>(x: T): Header<T> & { x: T } { return { size: 1 }; }`,
    [2322, 2322, 2322, 2322]);

  // A stored value can satisfy both arms. A fresh object also needs
  // its explicit keys to be admissible in each possible result.
  verify(`type Side<T> = T extends boolean ? { left: string } : { right: number };
    function both<T>(): Side<T> {
      const data = { left: "yes", right: 1 };
      return data;
    }
    function left<T>(): Side<T> { return { left: "yes" }; }
    function fresh<T>(): Side<T> { return { left: "yes", right: 1 }; }
    function combined<T>(x: T): Side<T> & { x: T } {
      return { x, left: "yes", right: 1 };
    }`, [2322, 2322]);

  verify(`type Row<T> = T extends unknown ? { props: { id: number } } : never;
    function valid<T>(): Row<T> { return { props: { id: 1 } }; }
    function invalid<T>(): Row<T> { return { props: { id: 1, extra: 2 } }; }
    function spread<T>(): Row<T> { return { props: { id: 1, ...{ extra: 2 } } }; }`,
    [2322]);

  verify(`type Mark<T> = T extends unknown ? { tag: "open" } : never;
    function create<T>(): Mark<T> { return { tag: "open" }; }
    function send<T>(x: T): Mark<T> & { x: T } { return { tag: "open", x }; }
    function bad<T>(): Mark<T> { return { tag: "closed" }; }
    function run<T>(use: (arg: Mark<T>) => void) {
      use({ tag: "open" });
      use({ tag: "open", extra: 2 });
      return { tag: "open", extra: 2 } satisfies Mark<T>;
    }`, [2322, 2345, 1360]);

  // Occurrences of the distributed parameter in either branch block
  // this relation. A locally bound name does not capture it.
  verify(`type Pair<T> = T extends unknown ? { a: T } : never;
    type Alt<T> = T extends unknown ? { a: number } : { a: T };
    type Unpack<T> = T extends { item: infer V } ? V : number;
    type API<T> = T extends unknown ? { read<T>(x: T): T } : never;
    function inner<T>(x: T): Pair<T> { return { a: x }; }
    function other<T>(): Alt<T> { return { a: 1 }; }
    function captured<T>(): Unpack<T> { return 1; }
    function shadow<T>(): API<T> { return { read<U>(arg: U) { return arg; } }; }`,
    [2322, 2322, 2322]);

  // A local annotation can capture a type parameter through a block.
  verify(`function local<T, V>(v: V) {
      const current: T extends undefined ? V | undefined : V = v;
    }`, [2322]);

  verify(`declare let alpha: <T>() => (T extends true ? true : false) & boolean;
    declare let beta: <U>() => (U extends true ? true : false) & boolean;
    declare let alt: <T>() => (T extends true ? false : true) & boolean;
    alpha = beta;
    beta = alpha;
    alpha = alt;
    alt = beta;`, [2322, 2322]);

  verify(`declare let first: <T>() => (T extends number ? "x" : "y") & string;
    declare let reversed: <U>() => string & (U extends number ? "x" : "y");
    declare let other: <T>() => (T extends string ? "x" : "y") & string;
    first = reversed;
    reversed = first;
    first = other;`, [2322]);
});

console.log('Conditional targets, excess properties and generic intersections passed');
