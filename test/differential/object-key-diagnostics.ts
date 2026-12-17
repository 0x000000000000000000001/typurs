let unassigned: symbol;
const bad = { [unassigned]: 1, [{}]: "bad", [missing + 1]: 3 };
const duplicate = { 1: "first", [+1]: "again" };
const methods = { [true]() {}, get [false]() { return 1; } };
const generic = { id<T>(v: T) { return v; } };
const output: number = generic.id("not a number");
