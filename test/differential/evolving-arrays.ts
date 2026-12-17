function gather(input: number[], extra: boolean) {
    const values = [];
    for (const n of input) {
        values[values.length] = n;
    }
    const numbers: number[] = values;
    if (extra) values.unshift("start");
    values.push(...["end", 10] as const);
    const mixed: (string | number)[] = values;
    return values;
}
const mixed: (number|string)[] = gather([2,4,6], false);
const empty = [];
if (empty?.length) {}
const untouched = [];
const records = [];
const size: number = records.push({ id: 1 });
const item: number = records[0].id;
const saved = records;
records.push({ title: "title" });
const stable: {id:number}[] = saved;
let replaced = [];
replaced.push(1);
replaced = [true];
const flags: boolean[] = replaced;
replaced = [];
replaced.push("text");
const text: string[] = replaced;
const late = [];
late?.push?.(1);
const result: number[] = late;
const explicit: unknown[] = [];
explicit.push("text");
const alias = [];
alias.push(1);
export { alias };
const slots = [];
slots[0] = 123;
slots[1] = true;
const numberSlot: number = slots[0];
const booleanSlot: true = slots[1];
const either: (number|boolean)[] = slots;
const fromHeader = [];
for (fromHeader.push(1); false;) {}
const headerItems: number[] = fromHeader;
