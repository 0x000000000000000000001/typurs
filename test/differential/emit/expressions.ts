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
