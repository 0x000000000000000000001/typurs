class A {}
declare let s: string|number;
declare let opt: string|undefined;
declare const x: null|{a:string};
declare const key: unknown;
const b = s instanceof A;
const c = "foo" in x;
const d = opt in {};
const e = key in {};
const f = "key" in ({} as {});
const g = null instanceof A;
function find<T>(key: string, value: T) { return key in value; }
function test<T>(v: T) { return v instanceof A; }
