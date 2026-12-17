let sum = 0;
for (let i: number = 0, j: number = 5; i < j; i++, j--) sum += i + j;
for (let has = ("key" in {key:true}); has; has = false) sum++;
for (let [found = "key" in {}] of [[]]) {
    const test: boolean = found;
}
for (const of of [1, 2]) sum += of;
let async = 0;
for ((async) of [3, 4]) sum += async;
const pairs: [number, string][] = [[1, "one"], [2, "two"]];
let key: number;
let label: string;
for ([key, label] of pairs) {
    const k: number = key;
    const value: string = label;
}
for (const [k, v] of new Map([["one", true]])) {
    const name: string = k;
    const enabled: boolean = v;
}
const slot = { id: 0 };
for (slot.id of [1, 2]) sum += slot.id;
for (const { id, ...rest } of [{id: 1, title: "title"}]) {
    const name: string = rest.title;
    sum += id;
}
for (const [first] of [[1]] as const) {
    const literal: 1 = first;
}
async function visit(source: AsyncIterable<[number, string]>) {
    for await (const [id, value] of source) {
        const name: string = value;
        sum += id;
    }
}
for (const {x = 0} of [{}, {x: 2}]) {
    const n: number = x;
}
