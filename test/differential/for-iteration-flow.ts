before;
for (var before of [1,2]) {}
before;
function earlier(keys: string[]) {
    value;
    for (var value of keys) {
        const n: number = value;
    }
    value;
}
function maybeAssigned(keys: (string | undefined)[]) {
    maybe;
    for (var maybe of keys) {}
    maybe;
}
function assigned(keys: number[]) {
    slot = 1;
    const n: number = slot;
    for (var slot of keys) {}
}
function captured(keys: number[]) {
    function get() { return item; }
    for (var item of keys) get();
}
const nested: [number, string][] = [[1, "one"]];
let x: string, y: number;
for ([x, y] of nested) {}
let idx: number;
for ([idx = false] of [[1]]) {}
for (let {value} of [{value:1}]) { const wrong: string = value; }
value;
for (let i=0, j=0; i<1; ++i,++j) {}
i;
j;
