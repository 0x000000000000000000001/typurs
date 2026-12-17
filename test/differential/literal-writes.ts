declare function tuple<T extends unknown[]>(...args: T): T;
const one = 1 as const;
const fields = { code: one };
const list = [one];
let copied = one;
copied = 2;
let byName = fields.code;
byName = 2;
let byKey = fields["code"];
byKey = 2;
let element = list[0];
element = 2;
let slot = tuple(one)[0];
slot = 2;
let fresh = tuple(1)[0];
fresh = 2;
function get() { return one; }
const exact: 1 = get();

// Only the variable target of arithmetic and shift expressions is
// widened. A property or a plain assignment keeps its literal type.
let count: 0 = 0;
count = count + 1;
count = 3 ** 2;
count = 4 >> 1;
count = 1 | 2;
count = 3;
let label: "a" | "b" = "a";
label = "a" + "b";
label = "c";
fields.code = 2 + 3;
function adjust(n: 0, k: 3 | 4) {
  n = 1 + 2;
  k = k * 2;
}
