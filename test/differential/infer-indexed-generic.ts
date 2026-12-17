interface Entry<A> { tag: "value" }
type Read<T> = T extends Entry<infer U> ? U : never;
type View<T> = { [K in keyof T]: Read<T[K]> };
type Alias = [Entry<string>, Entry<number>];
type Obj = { x: Entry<42> };
declare const a: View<Alias>;
declare const b: View<Entry<boolean>[]>;
declare const c: View<Obj>;
declare const fromProperty: Read<Obj["x"]>;
declare const fromTuple: Read<Alias[0]>;
const s: string = a[0];
const n: number = a[1];
const v: boolean = b[0];
const answer: 42 = c.x;
const bad: string = a[1];
const wrongValue: 43 = c.x;
const wrongProperty: 43 = fromProperty;
const wrongSlot: number = fromTuple;
