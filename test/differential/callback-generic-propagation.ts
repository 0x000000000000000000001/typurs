type Fn<P, R> = (props: P) => R;
declare function lift<P, R>(fn: Fn<P, R>): Fn<P, R>;
declare function pair<P, R, Q, S>(first: Fn<P, R>, second: Fn<Q, S>): (p: P, q: Q) => [R, S];
declare function bind<P, R>(input: P, fn: Fn<P, R>): Fn<P, R>;
declare function bindLast<P, R>(fn: Fn<P, R>, input: P): Fn<P, R>;
declare function pipe<A, B, C>(left: Fn<A, B>, right: Fn<B, C>): Fn<A, C>;
declare function id<T>(value: T): T;
declare function key<T extends string>(value: T): T;
declare function list<T>(item: T): T[];
declare function box<T>(item: T): { item: T };
type Alias = <X extends number>(value: X) => X;
declare const numberKey: Alias;

const same = lift(key);
const name: "red" = same("red");
same(1);
const sameNumber = lift(numberKey);
sameNumber("oops");
const mirrored = pair(id, key);
const a: [number, "hi"] = mirrored(1, "hi");
mirrored("ok", 1);

const earlier = bind(3, id);
const later = bindLast(id, 3);
const goodNumber: number = earlier(1) + later(2);
earlier("oops");
later(false);
const boxList = pipe(list, box);
const names: string[] = boxList("a").item;
const wrong: string[] = boxList(1).item;

type Arg<F> = F extends (input: infer P) => any ? P : never;
declare const unknownInput: Arg<typeof id>;
declare const stringInput: Arg<typeof same>;
const widened: string = stringInput;
const bad: string = unknownInput;
const badNumber: number = stringInput;
