interface Chain<T> {
  choose<U extends T>(test: (v: T) => v is U): Chain<U>;
  choose(test: (v: T) => boolean): Chain<T>;
  look(): T;
}
declare const values: Chain<number | string>;
const good: Chain<number> = values.choose(x => typeof x === "number");
const invalid: Chain<boolean> = values.choose((x): x is number => x === "test");
