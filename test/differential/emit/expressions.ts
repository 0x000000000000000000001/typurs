type Flag = boolean
function decide(enabled: Flag, fallback?: number): number {
  if (enabled) return 7
  return fallback ?? 2
}
const factors: number[] = [1, 3, 5]
export const accepted = decide(true) * factors[1]
export const alternative = decide(false, 0)
export const missing = decide(false)
export const label = accepted > 10 ? "high" : "low"
export const template = `first=${(accepted as number) + 1}, nested=${`v=${missing}`}`
class Container<T> {
  public value: T;
  constructor(value: T) { this.value = value; }
  get(): T { return this.value; }
}
export const fromClass = new Container<number>(42).get()
let changes = 0;
function touch(): number { return ++changes; }
let mask: number | undefined;
mask ??= touch();
mask ||= touch();
mask &&= 42;
mask <<= 2;
mask >>= 1;
mask >>>= 1;
export const result = [mask, changes, 1 << 2 + 1, (3 + 4 as number) * 2, -42 >>> 1];

type Entry = { label: string; value: number };
const makeEntry = (n: number) => <Entry> /* keep */ { label: "ready", value: n as number };
const nested = () => <unknown><Entry>{ label: "wrapped", value: 3 };
const single = () => <{ value: number }>{ value: 4 };
const projected = () => <number>{ value: 5 }.value;
function acrossLines() {
  return <number>
    6;
}
export const objects = [makeEntry(2), nested(), single(), projected(), acrossLines()];

let counter!: number;
counter = 3;
const mutable: { first?: number, second?: number } = { first: 1, second: 2 };
const previous = counter++;
const next = --counter;
const removed = delete mutable?.first;
const erased = (counter++, delete mutable["second"]);
export const unaryValues = [previous, next, removed, erased, counter, typeof mutable.first, void counter];
