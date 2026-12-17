new Object({}, {});
new Object<number>();
Object(1, 2);
const num: number = new Object();
function diagnose(value: any, other: unknown) {
    if (typeof value === "string") value.noSuchProperty;
    if (typeof value === "number") value.noSuchProperty;
    if (typeof value === "boolean") value.noSuchProperty;
    if (typeof value === "symbol") value.noSuchProperty;
    if (typeof value === "undefined") value.noSuchProperty;
    if (value instanceof Error) value.noSuchProperty;
    if (other) return "item" in other;
    return false;
}
type Opaque = unknown;
function maybePrimitive(x: Opaque) {
    if (x != null) "item" in x;
    if (x) {
        const copy = x;
        "item" in copy;
    }
    "item" in x!;
}
