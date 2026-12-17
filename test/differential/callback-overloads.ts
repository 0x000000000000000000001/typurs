interface Box<T> { value: T }
declare function convert<R>(fn: (value: number) => Box<R>): R;
declare function select(id: number): Box<number>;
declare function select(name: string): Box<string>;
declare function ordered(name: string): Box<string>;
declare function ordered(id: number): Box<number>;
const invalid: number = convert(select);
const accepted: number = convert(ordered);
const mismatch: string = convert(ordered);
const explicit = convert<number>(select);
interface ByKind {
  (id: number): Box<number>;
  (name: string): Box<string>;
}
declare const overloaded: ByKind;
const result: string = convert(overloaded);
