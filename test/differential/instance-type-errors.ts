declare class Point<T> { value:T; constructor(value:T); }
class Label { readonly name = "label"; }
abstract class Abstract { value=1; }
declare class Base<T> { readonly id:T; }
type Instance<T extends new (...args: any[]) => any> = InstanceType<T>;
type Cases = InstanceType<typeof Label | typeof Abstract>;
declare const point: InstanceType<typeof Point<number>>;
declare const unknown: InstanceType<typeof Point>;
declare const label: InstanceType<typeof Label>;
declare const abs: InstanceType<typeof Abstract>;
declare const base: InstanceType<typeof Base<string>>;
declare const other: Instance<new() => Label>;
declare const both: Cases;
const badPoint: string = point.value;
const badUnknown: string = unknown.value;
const badLabel: number = label.name;
const badAbstract: string = abs.value;
const badBase: boolean = base.id;
const badOther: number = other.name;
const badBoth: number = both.name;
type Bad = InstanceType<string>;
type NotClass = InstanceType<() => Label>;
type NoArg = InstanceType;
type Extra = InstanceType<typeof Point, number>;
