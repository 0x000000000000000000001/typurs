interface Entry<A> { value: A }
declare function run<A, B>(value: Entry<A>, transform: (entry: Entry<A>) => Entry<B>): Entry<B>;
declare function watch<T>(fn: (value: T) => boolean): (entry: Entry<T>) => Entry<T>;
declare function withOptions<T>(options: { check: (value: T) => boolean }): (entry: Entry<T>) => Entry<T>;
declare const item: Entry<string>;
export const observed = run(item, watch(value => value.length > 0));
export const withObject = run(item, withOptions({check: s => s.length > 1}));
export const numberOutput: Entry<number> = observed;
export const numberOutput2: Entry<number> = withObject;
run(item, watch(value => value.absent() === "1"));
run(item, withOptions({check: s => s.absent() === "1"}));
run(item, watch((s: number) => s > 0));
const expected: Entry<string> = observed;
const expectedFromObject: Entry<string> = withObject;
type Mapper<T, U> = (x: T) => U;
declare function lift<T, U>(mapper: Mapper<T, U>): Mapper<T, U>;
export const size: Mapper<string, number> = lift(input => input.length);
export const noProperty: Mapper<string, number> = lift(input => input.absent);
