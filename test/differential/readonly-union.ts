interface Entry { state: "open"; value: number; extra?: string }
interface Frozen { state: "closed"; readonly value: number; readonly extra?: string }

declare let entry: Entry | Frozen;
entry.value = 3;
entry["value"]++;
delete entry.extra;
if (entry.state === "open") entry.value = 1;
if (entry.state === "closed") entry.value = 2;

declare let reversed: Frozen | Entry;
reversed.value += 1;
const collected: number = reversed.value;

declare const key: "left" | "right";
declare const pair: { readonly left: number; right: number };
pair[key] = 1;
pair.right = 2;

declare let numbers: readonly number[] | number[];
numbers[0] = 1;
numbers.length = 5;
declare const tuple: [number] | readonly [number];
tuple[0] = 1;

declare const bag: { readonly [name: string]: number } | { amount: number };
bag.amount = 2;
declare const mutable: { readonly key: number } & { key: number };
mutable.key = 1;
