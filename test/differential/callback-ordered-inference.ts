interface Producer<T> { (): T }
interface Consumer<T> { (value: T): void }
declare function run<T>(consume: Consumer<T>, produce: Producer<T>): T;
const label: string = run(text => text.length, () => "abc");
const count: number = run(n => n.toFixed(), () => 42);
const task = run(item => item.code.toUpperCase(), () => ({ code: "ready" }));

declare function pipe<A, B, C>(a: A, f: (item: A) => B, g: (next: B) => C): C;
const converted: string = pipe("abc", word => word.length, size => size.toFixed());

declare function compose<F extends (...args: any[]) => <G>(x: G) => void>(fn: F): F;
const nested = compose(<K extends string>(label: K) => row => ({ label, row }));

declare function project<T, U>(values: [T, U]): [U, T];
const reversed: [number, string] = project(["abc", 3]);
declare function put<E, B extends E>(items: E[], item: B): B;
const row = put([] as [string, number][], ["first", 1]);
