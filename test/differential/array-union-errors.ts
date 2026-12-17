declare const mixed: number[] | string[];
declare const readers: readonly number[] | string[];
mixed.map(v => v.length);
mixed.map((v: string) => v);
mixed.map((v, i, a) => a.push(v));
readers.map((v, i, a) => a.push(v));
readers.filter((v, i, a) => a.push(v));
mixed.push(1);
mixed.includes(1);
mixed.map<number>(v => v);
readers.reduce((previous, value) => previous + 1, 0);
([] as [string] | readonly [number?]).filter(v => v.toString());
interface Done { (e: null, x: number): void; (e: Error, x: null): void }
declare function accept(cb: Done): void;
accept((e, x) => { e.message; x.toFixed(); });
accept((e: null, x: number) => {});
declare function evaluate<T>(tasks: ((s: string) => T)[]): T;
const wrong: string = evaluate([s => s.length, v => v.length]);
evaluate([s => s.length, t => t]);
new ResizeObserver(([entry], observer) => {
    entry.contentRect.width = 3;
    entry.contentBoxSize.push(entry.contentBoxSize[0]);
    observer.observe(entry.target, { box: "invalid" });
    observer.missing();
});
new ResizeObserver(42);
setTimeout(123, 1);
setTimeout(() => 4, "bad");
setTimeout((arg) => arg, 2);
