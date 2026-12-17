declare function shape<T extends { id: string }>(x: {[P in keyof T]: T[P]}): T;
const input = shape({id: "x", extra: 2});
const n: number = input.extra;
const wrong: string = input.extra;
const missing = shape({extra: 1});
interface Cell { flagged: boolean }
declare function merged<K extends string>(...xs: { [P in K]?: Cell }[]): { [P in K]: Cell };
const result = merged({}, {one: { flagged: true }}, {two: { flagged: false }});
const two: boolean = result.two.flagged;
const no: boolean = result.missing.flagged;
const invalid = merged({one: {flagged: 1}});
declare function add<T extends {a: number}>(v: {id: string} & T): T;
const x = add({id: "abc", a: 2, b: true});
const b: boolean = x.b;
const c: string = x.b;
