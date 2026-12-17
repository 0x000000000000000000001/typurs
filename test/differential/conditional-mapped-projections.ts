// Mapping after the outer condition substitutes T into both owners.
type ReadProps<T> = T extends object ? {
  [K in keyof T as T[K] extends { value: unknown } ? K : never]:
    T[K] extends { value: infer V } ? V : never
} : never;
type View = ReadProps<{ label: { value: string }, count: { value: number }, skip: boolean }>;
const row: View = { label: "ok", count: 1 };
const count: number = row.count;
const wrong: string = row.count;
const wrongKey: View = { label: "name", count: "n" };

type Choose = { [K in "a" | "b"]: { a: K, b: K[] }[K] };
const pick: Choose = { a: "a", b: ["b"] };
const other: Choose = { a: "b", b: ["a"] };
type Optional = { [K in "x" | "y"]: { x?: number, y: string }[K] };
const absent: Optional = { x: undefined, y: "x" };
const present: number = absent.x;

interface Box<T> { data: { leaf: T } }
interface Left { item?: Box<string>["data"]["leaf"] }
interface Right { item?: Box<number>["data"]["leaf"] }
declare const source: Left;
const match: { item?: Box<string>["data"]["leaf"] } = source;
const mismatch: Right = source;
