const Build = Object;
const first: object = new Object();
const second: Object = new Build(null);
const prototype: object = Build.prototype;
const converted: number = Build("text");
const converted2: boolean = Object();

function shadow(Object: { new(value: string): { count: number } }) {
    return new Object("key").count;
}
function guarded(value: any, other: unknown) {
    if (value instanceof Object) value.invoke();
    if (value instanceof Function) value.extra;
    if (typeof value === "string") value.charAt(0);
    if (value instanceof Date) value.getDate();
    if (other instanceof Object) return "item" in other;
    return false;
}
function checked(value: Date | string) {
    if (value instanceof Object) return value.getFullYear();
    return value.length;
}
declare function isEntity(x: unknown): x is {};
function byDeclaration(a: {}, b: unknown) {
    if (isEntity(b)) return "value" in b;
    return "value" in a;
}
