// A generic base can contribute a discriminant even if it lacks the
// property selected by the outer conditional.
interface API<T> {
  clone(): this;
  map<U>(f: (item: T) => U): API<U>;
  nested: { value: T };
  overload(key: "id"): number;
  overload(key: "name"): string;
}
interface Service<T> extends API<T> { value: T }
interface Derived<T> extends Service<T> {}
type Alias<T> = Derived<T>;
type Good<T> = T extends { value: string } ? 1 : 0;
type Reads<T> = T extends { nested: { value: number } } ? 1 : 0;
type Self<T> = T extends { clone(): { value: string } } ? 1 : 0;
type WithTag<T> = Alias<T> & { tag: "ok" };
const ok: Good<WithTag<string>> = 1;
const no: Good<WithTag<number>> = 0;
const reading: Reads<WithTag<number>> = 1;
const clone: Self<WithTag<string>> = 1;
const fail: Good<WithTag<number>> = 1;
const reverse: Reads<WithTag<string>> = 1;

interface Mark<K> { state: K; clone(): this }
interface Extra<K> extends Mark<K> {}
type Inter<K> = Extra<K> & { state: "open" };
type Wrapped<T> = [T] extends [{ value: string }] ? true : false;
const conflict: Wrapped<Inter<"closed">> = true;
const mixed: Wrapped<Inter<"closed" | "open">> = false;
const same: Wrapped<Inter<"open">> = false;
const wrong: Wrapped<Inter<"open">> = true;
declare const marker: unique symbol;
interface Tagged<T> { [marker]: T; attr: number }
type Branded<T> = Tagged<T> & { payload: string };
type HasSymbol<T> = T extends { [marker]: number } ? true : false;
const tags: HasSymbol<Branded<number>> = true;
const bad: HasSymbol<Branded<string>> = true;
