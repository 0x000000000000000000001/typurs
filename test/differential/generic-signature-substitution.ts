// Instantiating a method table may share only signatures independent of T.
interface Channel<T> {
  ping(value: number): string;
  read(): T;
  readAsArray(): readonly T[];
  take(items: [T, boolean]): void;
  takeOptional(item: T | undefined): void;
  project(f: (value: T) => string): string;
  shadow<T>(arg: T): T;
  boxed(): { payload: T };
  fallback<V = T>(): V;
}
declare const text: Channel<string>;
declare const count: Channel<number>;
const message: string = text.ping(1);
const result: number = count.read();
const renamed: number = text.shadow(1);
const name: string = count.shadow("x");
const box: number = count.boxed().payload;
const ok: string = text.fallback();
text.take(["x", true]);
count.takeOptional(undefined);
const bad1: number = text.read();
const bad2: readonly string[] = count.readAsArray();
text.take([10, true]);
count.takeOptional("x");
text.project((value: number) => "x");
const bad3: boolean = count.boxed().payload;
const defaulted = text.fallback();
const bad4: number = defaulted;

type Nested<A, B> = A extends { wrap: infer B } ? [B, B] : [B, B];
const captured: Nested<{wrap: string}, number> = ["x","y"];
const outer: Nested<boolean, number> = [1,2];
const invalidCaptured: Nested<{wrap: string}, number> = ["x",1];
const invalidOuter: Nested<boolean, number> = ["x",2];
