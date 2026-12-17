interface Actions<T> { sample: T; inspect: (value: T) => void }
declare function configure<T>(factory: () => Actions<T>): T;
const good: number = configure(() => ({ sample: 1, inspect: x => x.toFixed() }));
configure(() => ({ sample: "a", inspect: x => x.missing() }));

declare function compute<A, B>(seed: A, factory: (item: A) => { run: (value: A) => B }): B;
const length: number = compute("label", seed => ({ run: text => text.length }));
const wrong: string = compute("label", seed => ({ run: text => text.length }));

declare function wrap<F extends Function>(fn: F): F;
declare function accept(fn: ((word: string) => boolean) | null): void;
accept(wrap(word => !!word.length));
accept(wrap(word => word.unknown()));
accept(wrap(word => word.length));
declare function memo<T>(producer: () => T): T;
const fn: (s: string) => number = memo(() => s => s.length);
const invalid: (s: string) => number = memo(() => s => s.missing());
const ambiguous: ((s: string) => void) | ((n: number) => void) = wrap(x => x);

declare function inspect<T>(item: T, f: (item: T) => { ok: boolean }): void;
inspect("name", item => ({ ok: item }));
