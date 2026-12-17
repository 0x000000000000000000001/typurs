interface Fluent<T> { value: T; clone(): this; nested: { path: T } }
interface Extended<T> extends Fluent<T> { serial: number }
interface Stamp { tag: "ok" }
type Item = Extended<string> & Stamp;
declare const item: Item;
const one: {value:string} = item;
const clone: {clone():Item} = item;
const tag: {tag:string} = item;
const alias: {nested:{path:string}} = item;
const incompatible: {value:number} = item;
const other: {clone():{serial: string}} = item;
const wrongLiteral: "ok" = item;
declare const labelled: "yes" & {id: number};
const stillLiteral: "yes" = labelled;
declare const both: {count?:number} & {count:number};
const must: {count:number} = both;
declare const optional: {count?:number} & {tag:"ok"};
const required: {count:number} = optional;
declare const hidden: unique symbol;
interface Barrier { [hidden]: string }
declare const indexed: Barrier & Stamp;
const reading: { [hidden]: string } = indexed;
const otherKey: { [hidden]: number } = indexed;
interface Dictionary { [key:string]: string }
declare const full: Dictionary & {source:string};
const all: { [key:string]: string } = full;
type Pack<T> = T extends {value: string} ? "ok" : "bad";
const good: Pack<Item> = "ok";
const no: Pack<Item> = "bad";

interface Left { x: number }
interface Right { y: string }
interface Both extends Left, Right {}
declare const bothBases: Both;
declare const together: Left & Right;
const weakBase: {z?: number} = bothBases;
const weakIntersection: {z?: number} = together;
const weakSeveral: {z?: number; w?: string} = together;
const inCommon: {x?: number} = together;
const weakNumber: {0?: string} = together;
const weakAnonymous: {z?: number} = {} as {x:number} & {y:string};
const weakEmpty: {z?: number} = {} as {} & {};
declare const indexedOnly: { [key: string]: string } & { [key: number]: string };
const weakIndex: {z?: string} = indexedOnly;

// Only incompatible discriminants reduce the entire intersection to never.
declare const impossible: { kind: "circle" } & { kind: "square" };
declare const otherDomain: { kind: "circle" } & { kind: number };
declare const disjoint: { kind: "circle" } & { kind: "line" | 1 };
declare const maybeConflict: { kind: "circle" } & { kind?: "square" };
declare const widened: { kind: string } & { kind: number };
declare const optionalPair: { kind?: "circle" } & { kind?: "square" };
declare const explicitlyNever: { kind: never } & { kind: number };
const weakCases: { unrelated?: string }[] =
  [impossible, otherDomain, disjoint, maybeConflict, widened, optionalPair, explicitlyNever];
const strings: string[] =
  [impossible, otherDomain, disjoint, maybeConflict, widened, optionalPair, explicitlyNever];
declare const same: { kind: "right" } & { kind: 'right' };
const sameCase: { unrelated?: number } = same;

declare const overlap: { k: "cloud" | 1 } & { k: number | "sky" };
declare const separate: { k: "cloud" | "dot" } & { k: number | "sky" };
declare const equivalent: { k: 3 } & { k: 0x03 };
declare const distinct: { k: 3 } & { k: 4 };
const variants: string[] = [overlap, separate, equivalent, distinct];
