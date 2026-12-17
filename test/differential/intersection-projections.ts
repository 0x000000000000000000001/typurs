type Both = { count: number } & { note?: string };
const keep: Pick<Both, "count"> = { count: "x" };
const drop: Omit<Both, "count"> = { count: 5 };
declare function keys<K extends keyof Both>(input: Pick<Both, K>): K;
const yes: "count" = keys({ count: 1 });
const no: "note" = keys({ count: 1 });
const partial: "count" = keys({ count: 1, note: "done" });

interface State<T> { value?: T }
class Store<S> {
  write<K extends keyof S>(patch: Pick<S, K>) {}
}
class Extended<V, S> extends Store<S & State<V>> {
  change(value: V) {
    this.write({ value });
  }
}
function generic<U>(candidate: string) {
  const x: (U & { tag: string })["tag"] = candidate;
  const y: Pick<U & { tag?: string }, "tag"> = {};
  const z: Pick<U & { tag?: string }, "tag"> = { tag: candidate };
}

type Options<T> = { [K in keyof T]?: boolean };
function lookup<T>(values: Options<T>, key: keyof T) {
  const flag: boolean | undefined = values[key];
  const required: boolean = values[key];
  const invalid: Options<T>[keyof T] = 1;
}
