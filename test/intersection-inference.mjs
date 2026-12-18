import { withDiagnostics } from './check-diagnostics.mjs';

const reader = `
interface Box<T> { value: T }
declare function read<T>(box: Box<T>): T;
`;

withDiagnostics('intersection-inference', verify => {
  // Infer before assignment so the expected result cannot supply T.
  verify(reader + `
declare const tagged: Box<string> & { tag: string };
declare const reversed: { tag: string } & Box<"ok">;
declare const refined: Box<string> & { value: "ok" };
declare const shared: Box<string> & Box<"ok">;
const text = read(tagged);
const literal = read(reversed);
const narrowed = read(refined);
const combined = read(shared);
const wrong: number = text;
const a: "ok" = literal;
const b: "ok" = narrowed;
const c: "ok" = combined;`, [2322]);

  // Both the input and the output of the inferred function use the
  // same type parameter, as in a field decorator's initializer.
  verify(`
interface Channel<S, T> { get(s: S): T; set(s: S, value: T): void }
declare const annotated: Channel<{ id: number }, string> & { name: string };
declare function clone<S, T>(c: Channel<S, T>): (value: T) => T;
const copy = clone(annotated);
const result: string = copy("hello");
copy(0);`, [2345]);

  // Conflicting discriminants reduce the entire argument to never.
  // A property of type never can still contribute its own type.
  verify(reader + `
declare const conflicting: Box<"left"> & Box<"right">;
declare const empty: Box<never>;
declare const broad: { value: string } & { value: number };
declare const impossible: { value: string, mode: "A" } & { mode: "B" };
const ok: never = conflicting;
const wrong: never = broad;
const alsoOk: never = impossible;
const first = read(conflicting);
const second = read(empty);
const third = read(broad);
const fourth = read(impossible);
const a: never = first;
const b: never = second;
const c: never = third;
const d: never = fourth;`, [2322, 2322, 2322]);
});
