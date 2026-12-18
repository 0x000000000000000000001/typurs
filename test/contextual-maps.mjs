import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('contextual-maps', verify => {
  // Callable interfaces and function types carry input evidence through nested factories.
  verify(`interface Pred<A> {
  (a: A): boolean;
}
interface Left<E> {
  kind: "L";
  error: E;
}
interface Right<A> {
  kind: "R";
  data: A;
}
type Either<E, A> = Left<E> | Right<A>;
declare function exists<A>(pred: Pred<A>): <E>(v: Either<E, A>) => boolean;
declare function existsFixed<A>(pred: Pred<A>): (v: Either<string, A>) => boolean;
declare function existsSimple<A>(pred: Pred<A>): <E>(v: Right<A>) => boolean;
declare function existsPlain<A>(pred: Pred<A>): (v: Right<A>) => boolean;
declare function existsShadow<A>(pred: Pred<A>): <A>(v: Right<A>) => boolean;
declare function filter<A>(predicate: Pred<A>): (as: ReadonlyArray<A>) => ReadonlyArray<A>;
declare function refined<A>(predicate: Pred<A>): <B extends A>(bs: ReadonlyArray<B>) => ReadonlyArray<B>;
declare function pipe<A, B>(arg: A, op: (a: A) => B): B;
declare const es: Either<string, number>[], rs: Right<number>[];
const a0: Pred<Either<string, number>> = exists(n => n > 0);
const b0: (v: Either<string, number>) => boolean = exists(n => n > 0);
const c0 = pipe(es, filter(exists(n => n > 0)));
const d0 = pipe(es, refined(exists(n => n > 0)));
const e0 = pipe(es, filter(exists(n => n.bad > 0)));
const a1: Pred<Either<string, number>> = existsFixed(n => n > 0);
const e1 = pipe(es, filter(existsFixed(n => n.bad > 0)));
const a2: Pred<Right<number>> = existsSimple(n => n > 0);
const b2: (v: Right<number>) => boolean = existsSimple(n => n > 0);
const a3: Pred<Right<number>> = existsPlain(n => n > 0);
const c3 = pipe(rs, filter(existsPlain(n => n > 0)));
const e3 = pipe(rs, filter(existsPlain(n => n.bad > 0)));
const a4: Pred<Right<number>> = existsShadow(n => n > 0);
const b4: (v: Right<number>) => boolean = existsShadow(n => n > 0);
const c4 = pipe(rs, filter(existsShadow(n => n > 0)));
const e4 = pipe(rs, filter(existsShadow(n => n.bad > 0)));`, [2345, 18046, 2339, 2339, 2339, 18046, 18046, 18046, 18046]);

  // A returned type parameter can hide that evidence in the first overload.
  verify(`interface Pred<A> {
  (a: A): boolean;
}
interface Left<E> {
  kind: "L";
  error: E;
}
interface Right<A> {
  kind: "R";
  data: A;
}
type Either<E, A> = Left<E> | Right<A>;
declare function exists<A>(pred: Pred<A>): <E>(v: Either<E, A>) => boolean;
declare function pipe<A, B>(arg: A, op: (a: A) => B): B;
declare const es: Either<string, number>[], rs: Right<number>[];
interface Refinement<A, B extends A> {
  (x: A): x is B;
}
declare const filter: {
  <A, B extends A>(refinement: Refinement<A, B>): (as: ReadonlyArray<A>) => ReadonlyArray<B>;
  <A>(predicate: Pred<A>): <B extends A>(bs: ReadonlyArray<B>) => ReadonlyArray<B>;
  <A>(predicate: Pred<A>): (as: ReadonlyArray<A>) => ReadonlyArray<A>;
};
const x8 = pipe(es, filter(exists(n => n > 0)));
const y8 = pipe(es, filter(exists(n => n.bad > 0)));
const z8: Either<string, number>[] = x8;
declare const reversed: {
  <A>(predicate: Pred<A>): <B extends A>(bs: ReadonlyArray<B>) => ReadonlyArray<B>;
  <A, B extends A>(refinement: Refinement<A, B>): (as: ReadonlyArray<A>) => ReadonlyArray<B>;
  <A>(predicate: Pred<A>): (as: ReadonlyArray<A>) => ReadonlyArray<A>;
};
const x6 = pipe(es, reversed(exists(n => n > 0)));
const y6 = pipe(es, reversed(exists(n => n.bad > 0)));
const z6: Either<string, number>[] = x6;`, [2339, 4104, 18046, 18046, 4104]);

  // Literal results stay narrow when the context requires it, including through a promise.
  verify(`declare function invoke<T>(cb: () => T): T;
declare function mapper<T>(cb: (x: string) => T): T;
declare function make<T>(cb: () => T): { value: T };
type Flag = "left" | "right";
type Bits = 0 | 1 | 2;
declare const cond: boolean;
const a: 0 | 1 = invoke(() => 1);
const b: Bits = invoke(() => 1);
const c: 0 | 1 = invoke(() => 2);
const d: 0 = invoke(() => 0);
const e: 0 = invoke(() => 1);
const f: Flag = invoke(() => "left");
const g: Flag = invoke(() => "other");
const h: Flag = invoke(() => {
  if (cond) return "left";
  return "left";
});
const i: Flag = mapper(t => "left");
const j: Flag = mapper(t => t);
const k: Flag = invoke((): string => "left");
const l: Promise<Flag> = Promise.resolve().then(() => "left");
const m: Promise<Flag> = Promise.resolve().then(() => "other");
const n: Promise<Flag> = Promise.resolve().then(() => {
  if (cond) return "left";
  return "left";
});
const o: Promise<Flag> = Promise.resolve().then(() => {
  if (cond) return "left";
  return "right";
});
const p: { value: Flag } = make(() => "left");
const q: { value: Flag } = make(() => "other");
const r = invoke(() => "left");
const t: Flag = r;
const u: Flag = invoke(() => (cond ? "left" : "right"));
const v: 0 | 1 | undefined = invoke(() => 1);
const w: string | 1 = invoke(() => 1);
const x: Flag = invoke(() => {
  throw Error();
});`, [2322, 2322, 2322, 2322, 2322, 2322, 2322, 2322]);

  // Wider return annotations and incompatible literals still fail at the assignment.
  verify(`declare function wrap<T>(x: T): { value: T };
declare function make<T>(cb: () => T): { value: T };
declare function call<T>(cb: () => T): T;
type Flag = "left" | "right";
const a: { value: "x" } = wrap("x");
const b: { value: "x" } = wrap("y");
const c: { value: Flag } = wrap("left");
const h: Flag = call(() => "wrong" as string);
const i: Flag = call((() => "left") as () => string);
const j: "left" = call(() => "left" as Flag);
const k: Flag = call(() => "left" as Flag);
const l: Promise<"x"> = Promise.resolve().then(() => "x");
const m: Promise<"x"> = Promise.resolve().then(() => "y");
const r: Promise<Flag> = Promise.resolve("wrong");`, [2322, 2322, 2322, 2322, 2322, 2322]);

  // Another argument contributes only when it mentions a shared type parameter.
  verify(`interface Pred<A> {
  (a: A): boolean;
}
interface Left<E> {
  kind: "L";
  error: E;
}
interface Right<A> {
  kind: "R";
  data: A;
}
type Either<E, A> = Left<E> | Right<A>;
declare function exists<A>(pred: Pred<A>): <E>(v: Either<E, A>) => boolean;
declare function pipe<A, B>(arg: A, op: (a: A) => B): B;
declare const es: Either<string, number>[], rs: Right<number>[];
declare const tagged: {
  <A>(key: string, p: Pred<A>): <B extends A>(v: ReadonlyArray<B>) => ReadonlyArray<B>;
  <A>(key: string, p: Pred<A>): (v: ReadonlyArray<A>) => ReadonlyArray<A>;
};
const x0 = pipe(
  es,
  tagged(
    "tag",
    exists(n => n > 0)
  )
);
const y0 = pipe(
  es,
  tagged(
    "tag",
    exists(n => n.bad > 0)
  )
);
declare const seeded: {
  <A>(key: A, p: Pred<A>): <B extends A>(v: ReadonlyArray<B>) => ReadonlyArray<B>;
  <A>(key: A, p: Pred<A>): (v: ReadonlyArray<A>) => ReadonlyArray<A>;
};
const x1 = pipe(
  es,
  seeded(
    es[0],
    exists(n => n > 0)
  )
);
const y1 = pipe(
  es,
  seeded(
    es[0],
    exists(n => n.bad > 0)
  )
);`, [18046, 18046, 2339]);

  console.log('Contextual callback signatures and overloaded factories passed');
});
