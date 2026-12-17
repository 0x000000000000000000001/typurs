type Producers<T> = { [K in keyof T]: () => unknown };
function use<T extends Producers<T>, K extends keyof T>(item: ReturnType<T[K]>) {
  const unknownResult: unknown = item;
  const assumed: string = item;
  if (typeof item === "string") {
    const safe: string = item;
  }
}
type Readers<T> = { [K in keyof T]: () => number };
function checked<T extends Readers<T>, K extends keyof T>(item: ReturnType<T[K]>) {
  const n: number = item;
  const wrong: boolean = item;
}
