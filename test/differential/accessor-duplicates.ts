const setters = { get x() { return 1; }, set x(v) {}, set x(v) {} };
const getters = { set x(v: number) {}, get x() { return 1; }, get x() { return "separate"; } };
const before = { get x() { return 1; }, get x() { return 2; }, set x(v) {} };
const mixed = { set x(v: number) {}, get x() { return 1; }, x: 2 };
const methods = { get x() { return 1; }, set x(v: number) {}, x() {} };
const symbol = Symbol();
const symbols = { get [symbol]() { return "x"; }, set [symbol](s) {}, set [symbol](n: number) {} };
const repeated = {
  get a() { return 1; }, get a() { return 2; },
  set b(v: number) {}, set b(v: string) {}
};
