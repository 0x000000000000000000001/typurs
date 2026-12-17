const pending = [];
for (const n of pending) {
    const unreachable: never = n;
}
pending[0];
var keys = [];
for (var key in keys) {
    keys.hasOwnProperty(key);
}
const rows = [];
rows.push(1);
const before: string[] = rows;
rows.unshift("entry");
const after: number[] = rows;
const captured = () => rows[0];
const names = [];
names.push(...["left", "right"] as const);
const labels: ("left" | "right")[] = names;
const count: number = names[0];
const typed: never[] = [];
typed.push(1);
const fixed = [[]];
fixed[0].push("item");
export const publicList = [];
publicList.push(1);
const frozen = [] as const;
frozen.push(1);
let fresh = [];
fresh = [1];
fresh.push("a");
fresh[1] = "not numeric";
const wrong: string[] = fresh;
const slot = [];
slot[0] = 1;
slot[1] = true;
const total: number = slot[0];
const ambiguous = [];
ambiguous[true] = "bad";
function choose(test: boolean) {
    let list = [];
    if (test) list.push(true);
    else list.push("x");
    const wrong: boolean[] = list;
}
function copy(numbers: number[]) {
    const output = [];
    for (const value of numbers) output.push(value);
    return output;
}
const wrongCopy: string[] = copy([1, 2]);
const wrongSlot: number = slot[1];
const wrongSlots: number[] = slot;
const fixedValues = [];
fixedValues.push(1);
fixedValues.splice(0, 1, "bad");
const saved = fixedValues;
saved.push("bad");
const inserted = [];
inserted.push("item");
for (inserted[0] of [1]) {}
const fromUpdate = [];
for (let i=0; i<3; i++, fromUpdate.push(i)) {}
const badUpdate: string[] = fromUpdate;
