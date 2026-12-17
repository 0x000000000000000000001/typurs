declare const unknownInput: unknown;
declare const maybeItems: string[] | undefined;
declare const maybeBoth: string[] | null | undefined;
for (const item of unknownInput) {}
for (const item of maybeItems) {}
for (const item of maybeBoth) {}
for (const item of undefined) {}
for (const item of null) {}
declare const invalid: { [Symbol.iterator](): { next(): string } };
declare const invalidReturn: { [Symbol.iterator](): { next(): {value: string}; return: number } };
declare const invalidThrow: { [Symbol.iterator](): { next(): {value: number}; throw: string } };
declare const invalidAsync: { [Symbol.asyncIterator](): { next(): Promise<number> } };
for (const item of invalid) {}
for (const item of invalidReturn) {const n: number = item;}
for (const item of invalidThrow) {const s: string = item;}
async function consume() {
    for await (const item of invalidAsync) {}
    for await (const item of invalid) {}
}
type X = { x: "x" };
type Y = { y: "y" };
declare const both: X[] & Y[];
for (const item of both) {
    const a: "x" = item.x;
    const b: "y" = item.y;
    const bad: "x" = item.y;
}
declare const dynamic: { [Symbol.iterator](): { next(): any } };
for (const item of dynamic) {const n: never = item;}
interface Incompatible extends Iterator<number>, Iterable<string> {}
function* incompatible(): Incompatible {}
declare const invalidThen: { [Symbol.asyncIterator](): { next(): { then(): void } } };
async function* delegate() { yield* invalidThen; }
for (const item of (Math.random() ? [1] : undefined)) {}
