// Keep one inference context per key when reversing wrapped projections.
type Boxes<T> = { [K in keyof T]: { value: T[K] } };
declare function unwrap<T>(boxes: Boxes<T>): T;
const record = unwrap({ title: {value: "draft"}, year: {value: 2026} });
const title: string = record.title;
const wrong: number = record.title;
const year: number = record.year;
declare function element<T>(arrays: { [K in keyof T]: T[K][] }): T;
const items = element({ yes: [true], no: [1, 2] });
const ok: boolean = items.yes;
const bad: string = items.no;

type Select<S, R> = (state: S) => R;
declare function collect<S, T>(selectors: { [K in keyof T]: Select<S, T[K]> }): T;
const good = collect({ text: () => "ok", count: (s: unknown) => 4 });
const count: number = good.count;
collect({ bad: (s: any, extra: number) => extra });
collect({ bad: (s: string) => s });

type Actions<C, T> = { [K in keyof T]: { run: (context: C, owner: T) => void; value: T[K] } };
declare function derive<C, T>(actions: Actions<C, T>): [C, T];
const pair = derive({ data: { run: (ctx: string) => {}, value: 42 } });
const context: string = pair[0];
const number: number = pair[1].data;
