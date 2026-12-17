const one: 1 = +1;
const two: -2 = -2;
const falsy: false = !1;
const truthy: true = !false;
const empty: undefined = void (one + two);
let label!: string, mask!: number;
function run(data: { key?: number } | undefined) {
    const removed: boolean = delete data?.key;
    mask++;
    --mask;
    mask |= 1;
    label = typeof data;
    return mask++, removed;
}
