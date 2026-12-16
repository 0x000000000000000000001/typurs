interface Holder<T> { value: T }
declare class Factory {
  static select<T>(owner: typeof Factory, get: () => T): T;
  static wrap<T>(owner: typeof Factory, input: Holder<Holder<T>[]>): T[];
  static wrap<T>(owner: typeof Factory, input: Holder<T[]>): T[];
  static wrap<T>(owner: typeof Factory, input: Holder<T>[]): T[];
}
const actual = Factory.select(Factory, () => 1);
const wrong: string = actual;
interface Encoder { convert(value: number): string; convert(value: string): number }
declare const onlyNumber: {convert(value: number): string};
declare const reversed: {convert(value: string): number; convert(value: number): string};
const bad: Encoder = onlyNumber;
const good: Encoder = reversed;
