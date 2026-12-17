declare const mixed: number[] | string[];
declare const readers: readonly number[] | string[];
declare const tuple: readonly [number, boolean] | [string?];
declare const onlyWords: string[] | never[];
declare const nested: number[][] | string[];
declare const toSize: { (v: string): number; (v: number): number };
const size: number[] = onlyWords.map(v => v.length);
const sizes: number[] = nested.map(v => v.length);
const viaAlias = mixed.map;
const byName: number[] = viaAlias(toSize);
const selected: string[] = readers.filter((item): item is string => typeof item === "string");
const first: number | undefined = mixed.find(x => typeof x === "number");
const labels: string[] = mixed.map(v => v.toString());
const rows: (string[] | readonly number[])[] = readers.map((v, i, a) => a);
const one: (string | number | boolean | undefined)[] = tuple.map(item => item);
const folded: number | string = readers.reduce((acc, value) => acc, 0);
const names: string = mixed.reduceRight<string>((acc, v) => acc + v.toString(), "");
mixed.filter((value, i, array) => array.push(value));

interface Completion<T> {
    (error: null, value: T): unknown;
    (error: Error, value: null): unknown;
}
interface Job<T> { (callback: Completion<T>): unknown }
declare function processJobs<T>(jobs: Job<T>[], callback: Completion<T[]>): void;
processJobs([finish => setTimeout(() => finish(null, 2), 1)], (error, values) => {
    if (error) console.error(error.message);
    if (values) console.log(values.length);
});
declare function evaluate<T>(tasks: readonly ((s: string) => T)[]): T;
const output: number = evaluate([s => s.length, v => v.length]);
const watcher = new ResizeObserver(([entry], observer) => {
    const height: number = entry.contentRect.height;
    const width: number = entry.contentBoxSize[0].inlineSize;
    observer.observe(entry.target, { box: "border-box" });
    observer.disconnect();
});
clearTimeout(setTimeout(() => watcher.disconnect(), 1));
