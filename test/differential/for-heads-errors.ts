const records = [{ id: 1, name: "one" }];
for (let x = 1 in records) {}
for (let x, y in records) {}
for (const x, y of records) {}
for (const {id}: {id:number} of records) {}
for (let x = 1 of [1]) {}
for (var [key] in records) {}
for (var {key} in records) {}
for (const [key, key] of [[1,2]]) {}
for (const {missing} of records) {}
for (const [x] of records) {}
for (const {id} of records) {
    const wrong: string = id;
    id = 2;
}
let wrongKey: number;
for (wrongKey in records) {}
const locked = { value: 1 } as const;
for (locked.value of [1]) {}
declare function target(): string;
for (target() of ["x"]) {}
for (target() in records) {}
for (let i = 1, j = 2,; i < j; ++i) {}
for (let {x} of [{}, {x: 2}]) {
    const n: number = x;
}
for (const {x = 0} of [{}, {x: "two"}]) {
    const n: number = x;
}
