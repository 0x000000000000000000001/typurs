declare function make<T = string>(): T;
declare function fetchOne<T>(): T;
declare function take<T extends string | number = number>(): T;
declare function read<T extends number = 2>(): T;
declare function source<T = string>(count?: number): T;
declare function echo<T = boolean>(x: T): T;
declare function pair<T = string>(): { value: T };

const num: number = make();
const text: string = fetchOne();
const other: string = take();
const bool: boolean = take();
const literal: 1 = read();
const no: boolean = read();
const typed: number = source(3);
const badArg: number = echo("wrong");
const badExplicit: string = make<number>();
const plain = make();
const badPlain: number = plain;
const nested: { value: number } = pair();
function value(): number { return make(); }
function generic<U>(): U { return fetchOne(); }

declare function many<T>(): readonly T[];
declare function getPair<T, U = number>(x: T): [T, U];
declare function loader<V>(): { nested: { content: V } };
declare function tagged<T = boolean>(): T | null;
const letters: readonly string[] = many();
const names: [number, string] = getPair(1);
const wrongPair: [string, string] = getPair(1);
const box: { nested: { content: number } } = loader();
const safe: string | null = tagged();
const unsafe: string = tagged();
declare function pass<T>(value: T): T;
const wrongPass: number = pass("oops");
const missing: { other: number } = pair();
