declare const label: string;
declare const dynamic: symbol;
declare const first: unique symbol;
declare const second: unique symbol;
declare const invalid: boolean;

interface Keys {
  [first](n: number): number;
  [first](s: string): string;
  [second]: string;
  [Symbol.iterator](): number;
  [Symbol.toStringTag]: string;
  [label]: number;
  [label]: string;
}
interface Invalid {
  [invalid]: string;
  [Symbol.keyFor](): string;
  [missingKey]?(): string;
}
type RecordWithKeys = { [second]: number; [missingProp]: number; [invalid]: string };
class Example {
  [dynamic]() {}
  [dynamic]() {}
  [invalid] = 1;
  [missingField] = "hello";
}
interface Index { [key: symbol]: number; [first]: string }
interface Keyword { [false]: string; readonly [first](): string }
type NoKey = { [null]: number };
declare class Literal { [true]: number; [false](): string }
