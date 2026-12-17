interface Slot<T> { info: { out: T } }
interface Left<T> extends Slot<T> {}
interface Right<T> extends Slot<T> {}
interface Pair<T> extends Left<T>, Right<T> {}
type Out<T extends Slot<unknown>> = T["info"]["out"];
type Values<T> = T[keyof T] & {};
type Read<T extends Record<string, Slot<unknown>>> = { [K in keyof T]: T[K]["info"]["out"] };
type Material<T> = { [K in keyof T]: T[K] } & {};
type Color = Values<{ dark: "black"; light: "white"; empty: undefined }>;
type Data = Read<{ type: Pair<"entry">; color: Pair<Color> }>;
type Valid = Out<Pair<Material<Data & { count?: number }>>>;
const valid: Valid = { type: "entry", color: "black" };
const wrongColor: Color = undefined;
const wrongTag: "item" = valid.type;
const wrongCount: Valid = { type: "entry", color: "white", count: "one" };
const missing: Valid = { type: "entry" };
