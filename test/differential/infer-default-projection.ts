interface Entry<A = number> { tag: "value" }
type Read<T> = T extends Entry<infer U> ? U : never;
type View<T> = { [K in keyof T]: Read<T[K]> };
declare const a: Read<Entry>;
declare const b: View<Entry[]>;
declare const c: Read<{y: Entry}["y"]>;
const first: number = a;
const second: number = b[0];
const third: number = c;
const bad: string = a;
const bad2: 43 = b[0];
const bad3: boolean = c;
