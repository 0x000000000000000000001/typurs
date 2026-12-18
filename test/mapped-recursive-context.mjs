import { withDiagnostics } from './check-diagnostics.mjs';

// The mapped arm contributes tuple context. The unwrapped type in
// Transform can infer the source itself, including the callback result.
const recursive = `type Entry = [string, "map", unknown];
  type Transform<U extends Entry> = U[1] extends "map"
    ? [Validate<U[0]>, "map", (value: U[0]) => unknown]
    : U;
  type Validate<T> = T extends Entry
    ? Transform<T>
    : { [P in keyof T]: Validate<T[P]> };
  declare function accept<Item>(arg: Validate<Item>): Item;`;

const pair = `type Pair<T> = T extends [string, unknown]
    ? T[0] extends string ? [T[0], (value: T[0]) => unknown] : T
    : { [K in keyof T]: Pair<T[K]> };
  declare function read<T>(arg: Pair<T>): T;`;

withDiagnostics('mapped-recursive-context', verify => {
  verify(recursive + `
    const entry = accept(["tree", "map", text => text.length]);
    const obj = accept({ child: ["oak", "map", text => text.length] });
    const nested = accept([["elm", "map", text => text.length]]);
    const a: ["tree", "map", (x: "tree") => number] = entry;
    const b: ["oak", "map", (x: "oak") => number] = obj.child;
    const c: ["elm", "map", (x: "elm") => number] = nested[0];`);

  verify(recursive + `
    const entry = accept(["tree", "map", text => text.length]);
    const wrong: "leaf" = entry[0];
    const bad: string = entry[2]("tree");
    entry[2]("other");
    accept({ child: ["oak", "map", text => text.missing] });
    accept(["tree", "map", (n: number) => n]);`, [2322, 2322, 2345, 2339, 2322]);

  verify(pair + `
    const key = "oak";
    const entries = read([{ name: [key, text => text.length] }]);
    const good: ["oak", (arg: "oak") => number] = entries[0].name;
    const invalid: ["oak", (arg: "oak") => string] = entries[0].name;`, [2322]);

  verify(pair + `
    const mixed = read({ label: "oak", data: ["elm", text => text.length] });
    const widened: "oak" = mixed.label;
    const exact: "elm" = mixed.data[0];
    const n: number = mixed.data[1]("elm");`, [2322]);

  verify(pair + `
    type Alias<U> = Pair<U>;
    declare function forward<S>(source: Alias<S>): S;
    const key = "oak";
    const tag = Symbol();
    const base = { label: "tree" };
    const byName = forward({ [key]: ["oak", s => s.length] });
    const bySymbol = read({ [tag]: ["elm", s => s.length] });
    const merged = read({ ...base, data: ["elm", s => s.length] });
    const a: number = byName.oak[1]("oak");
    const b: number = bySymbol[tag][1]("elm");
    const c: number = merged.data[1]("elm");
    bySymbol[tag][1]("wrong");`, [2345]);

  verify(`type Numeric<T> = T extends [number, unknown]
      ? T[0] extends number ? [T[0], (arg: T[0]) => unknown] : T
      : { [P in keyof T]: Numeric<T[P]> };
    declare function convert<T>(item: Numeric<T>): T;
    const result = convert([12, value => value * 2]);
    const ok: [12, (value: 12) => number] = result;
    result[1](11);`, [2345]);

  verify(`type Shallow<T> = T extends [string, unknown]
      ? [T[0], (value: T[0]) => unknown] : { [P in keyof T]: T[P] };
    declare function shallow<T>(arg: Shallow<T>): T;
    const row = shallow(["abc", x => x.length]);
    const expected: ["abc", (value: "abc") => number] = row;
    shallow({ nested: ["abc", x => x.length] });`, [7006]);

  // A branch that cannot match the discriminant provides no callback
  // context. A local alias can hide the mapped validator entirely.
  verify(recursive + `
    accept(["oak", "other", value => value.length]);
    function local() {
      type Validate<T> = T;
      function accept<T>(value: Validate<T>): T { return value; }
      accept(["oak", "map", value => value.length]);
    }`, [7006, 7006]);

  verify(`type NoOwner<T> = T extends [string, unknown]
      ? [T[0], (x: T[0]) => unknown] : { [P in keyof T]: NoOwner<T[P]> };
    type NoMap<T> = T extends [string, unknown]
      ? T[0] extends string ? [T[0], (x: T[0]) => unknown] : T : unknown;
    declare function noOwner<T>(arg: NoOwner<T>): T;
    declare function noMap<T>(arg: NoMap<T>): T;
    noOwner(["abc", x => x.length]);
    noMap(["abc", x => x.length]);`, [7006, 7006]);

  // A homomorphic map reached through a conditional still preserves
  // primitives. Mapping a concrete keyof string visits its members.
  verify(`type Copy<T> = T extends null ? null : { [P in keyof T]: 0 };
    type Swap<T> = T extends string ? { [P in keyof T]: number } : never;
    const valid: Copy<string> = "text";
    const yes: Swap<string> = "text";
    const wrong: Copy<number> = "text";
    const alsoWrong: Copy<bigint> = "text";
    const concrete: { [P in keyof string]: number } = "text";`,
    [2322, 2322, 2322]);

  verify(`interface Props { when: (s: string) => boolean }
    declare function render<P extends Props>(
      opts: string extends keyof P ? P : { [K in keyof P]: P[K] }
    ): void;
    render({ when: value => value.length > 0 });`);
});

console.log('Recursive mapped tuple inference and callback results passed');
