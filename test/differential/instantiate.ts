function id<T>(v: T): T { return v; }
type Numeric = typeof id<number>;
const f: Numeric = id;
const first: number = f(1);
f("oops");
const x: string = f(2);
class Box<T> { value: T; constructor(v: T) { this.value = v; } }
declare const NumberBox: typeof Box<number>;
const ok: number = new NumberBox(1).value;
const fail: boolean = new NumberBox(1).value;
new NumberBox("x");
type Bad = typeof id<string,number>;
function none(a: string) { return a; }
type Bad2 = typeof none<number>;
