declare let a: {};
interface Weak { name?: string; }
declare let b: Weak;
const one = "x" in a;
const two = "x" in b;
declare const k: "name" | null;
const three = k in {};
const four = 1 instanceof null;
const five = 1 instanceof undefined;
declare let v: unknown;
const six = 1 instanceof v;
const seven = null in 3;
