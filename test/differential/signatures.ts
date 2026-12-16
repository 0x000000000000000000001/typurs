interface Entry { label: string; done?: boolean }
interface Factory { new(label:string): Entry }
interface Convert { <T>(x:T): T }
interface Dictionary<T> { [name:string]: T }
interface Named { tag: string; (value: string): number }
declare const factory: Factory;
declare const convert: Convert;
declare const named: Named;
const val: string = named.tag;
const count: number = named("hello");
const obj = new factory("hi");
const label: Entry["label"] = convert(obj.label);
const flags: Dictionary<boolean> = { yes:true };
const off: boolean = flags["no"];
const data = {"[[Construct]]": true, "": 42};
const real: boolean = data["[[Construct]]"];
const answer: number = data[""];
const bad = new data();
const invalid: number = label;
const badNew = new factory(true);
const wrong = named(12);
const mismatch: string = convert(123);
