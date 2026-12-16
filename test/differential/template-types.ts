type N = 1 | 2;
type Test = `x${N}z${"a"|"b"}`;
const a: Test = "x2zb";
const b: Test = "x2zc";
type Format = `${number}.${number}`;
const v: Format = "1.2";
const w: Format = "x.0";
type Tag = `<${string}>`;
const tag: Tag = "<this>";
const other: Tag = "this>";
type Left<T> = T extends `${infer Key}:${string}` ? Key : never;
const x: Left<"a:b"> = "b";
const z: Left<"hello"> = "hello";
type EventKeys<T> = { [K in keyof T as K extends string ? `on${Capitalize<K>}` : never]: T[K] };
const fs: EventKeys<{click:number; submit:string}> = {onClick: 1, onSubmit: "ok"};
fs.onClick = false;
type Keys = { [key: `data-${string}`]: number };
const m: Keys = {"data-value":3};
const n: Keys = {"data-x":"bad"};
const extra: Keys = {notData: 3};
const text: string = v;
function test(k: Tag) {
 const input: Tag = k;
 return k.length;
}
