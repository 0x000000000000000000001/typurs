import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('contextual-action-signatures', verify => {
  // An optional tag keeps the primitive type. Required and conflicting properties still fail.
  verify(`type Branded<T> = string & { extra?: T };
type Need<T> = string & { extra: T };
const name: Branded<number> = "name";
const required: Need<number> = "name";
const plain: { extra?: string } = "name";
const numeric: number & { extra?: boolean } = 42;
const unique: symbol & { extra?: boolean } = Symbol();
const badLength: string & { length?: string } = "name";
const lengthOk: string & { length?: number } = "name";
const empty: {} & { extra?: string } = "name";
const literal: ("x" | "y") & { extra?: string } = "x";
const reversed: { extra?: string } & string = "name";
const wrong: { extra?: string } & string = true;`, [2322, 2559, 2322, 2559, 2322]);

  // Weak object checks apply to the entire intersection, including unions and sequence types.
  verify(`type Weak = { tag?: number };
declare const other: { other: string };
const obj: Weak & object = other;
const empty: Weak & {} = other;
const broad: Weak & unknown = other;
const disjoint: Weak & { name?: number } = other;
const common: Weak & { other?: string } = other;
const mutable: Weak & string[] = ["x"];
const immutable: Weak & readonly string[] = ["x"];
const fn: Weak & ((n: number) => string) = n => n.toString();
const both: Weak & (string | number) = "abc";
const choices: Weak & ({ x?: number } | { y?: string }) = other;
const union: Weak & ({} | number) = other;
const tags: string & { extra?: boolean } & { xyz?: number } = "x";
const bad: string & { extra?: boolean } & { length?: string } = "x";
declare const pair: [string];
const tuple: Weak & [string] = pair;`, [2559, 2559, 2559, 2322, 2322, 2322]);

  // Each handler gets the state type from the reducer and its payload from its own tag.
  verify(`type Tag<P> = string & { readonly payload?: P & never };
type Handler<S, P> = P extends void ? (s: S) => S : (s: S, p: P) => S;
interface Action<S, P> { type: Tag<P>; run: Handler<S, P> }
declare function action<S, P>(type: Tag<P>, fn: Handler<S, P>): Action<S, P>;
declare function reduce<S>(seed: S, ...handlers: Action<S, any>[]): S;
interface Model { count: number; label: string }
declare const model: Model;
const increment: Tag<number> = "increment";
const reset: Tag<void> = "reset";
const rename: Tag<string> = "rename";
const updated = reduce(model, action(increment, (s, p) => s), action(reset, s => s));
const count: number = updated.count;
const rejected: string = updated.count;
reduce(model,
  action(increment, (s, p) => ({ ...s, count: s.count + p })),
  action(rename, (s, p) => ({ ...s, label: p }))
);
reduce(model, action(increment, (s, p) => { p.length; return s }));
reduce(model, action(reset, s => { s.count.toUpperCase(); return s }));
reduce(model, action(increment, (s, p) => s), action(rename, (s, p) => { s.unknown; return s }));
reduce(model, action(reset, s => s), action(increment, (s, p) => { p.toFixed(); return s }));
reduce(model, action(increment, (s, p) => ({ count: p })));
reduce(model, action(rename, (s, p) => ({ ...s, count: p })));`, [2322, 2339, 2339, 2339, 2741, 2322]);

  // Fixed and rest arguments supply the same context. An uncontextualized factory stays independent.
  verify(`interface State { n: number }
type Handler<S, P> = P extends void ? (s: S) => S : (s: S, p: P) => S;
interface Action<S, P> { tag: P; run: Handler<S, P> }
declare function create<S, P>(tag: P, cb: Handler<S, P>): Action<S, P>;
declare function fixed<S>(s: S, handler: Action<S, any>): void;
declare function rest<S>(s: S, ...handlers: Action<S, any>[]): void;
declare const init: State, code: number;
const direct: Action<State, number> = create(code, (s, p) => s);
const bad: Action<State, number> = create(code, (s, p) => { s.bad(); return s });
fixed(init, create(code, (s, p) => s));
rest(init, create(code, (s, p) => s));
fixed(init, create(code, (s, p) => { s.bad(); return s }));
rest(init, create(code, (s, p) => { s.bad(); return s }));
fixed(init, create(code, (s, p) => { p.bad(); return s }));
rest(init, create(code, (s, p) => { p.bad(); return s }));
rest(init, create(code, (s: State, p) => s));
rest(init, create<State, number>(code, (s, p) => s));
const inferred = create(code, (s, p) => s);
const assigned: Action<State, number> = inferred;`, [2339, 2339, 2339, 2339, 2339, 2322]);

  // A state consisting of methods alone works with the same conditional signature.
  verify(`interface State { n(): number }
type Handler<S, P> = P extends void ? (s: S) => S : (s: S, p: P) => S;
interface Action<S, P> { tag: P; run: Handler<S, P> }
declare function create<S, P>(tag: P, cb: Handler<S, P>): Action<S, P>;
declare function rest<S>(s: S, ...handlers: Action<S, any>[]): void;
declare const init: State, code: number;
rest(init, create(code, (s, p) => s));
rest(init, create(code, (s, p) => { s.bad(); return s }));`, [2339]);

  // Context preserves both data and methods, including inside a generic scope.
  verify(`interface State { n: number; m(): number }
interface Action<S, P> { run: (state: S, p: P) => S }
declare function create<S, P>(tag: P, cb: (s: S, p: P) => S): Action<S, P>;
declare function fixed<S>(s: S, handler: Action<S, any>): void;
declare function rest<S>(s: S, ...handlers: Action<S, any>[]): void;
declare const init: State;
const a: Action<State, number> = create(1, (s, p) => { s.n.toUpperCase(); return s });
const b: Action<State, number> = create(1, (s, p) => { s.m().toUpperCase(); return s });
rest(init, create(1, (s, p) => { s.n.toUpperCase(); return s }));
fixed(init, create(1, (s, p) => { p.length; return s }));
fixed(init, create(1, (s, p) => ({ n: s.n + p, m: s.m })));
rest(init, create(1, (s, p) => ({ n: s.n + p, m: s.m })));
rest(init, create(1, (s, p) => ({ n: s.n + p })));
rest(init, create(1, (s, p) => ({ n: "x", m: s.m })));
rest(init, create(1, (s, p) => ({ n: s.n, m: s.m, extra: 2 })));
rest(init, create(1, (s: State, p) => s));
function shadow<State>(x: State) {
  rest(x, create(1, (s, p) => { const a: State = s; return s }));
}`, [2339, 2339, 2339, 2339, 2741, 2322]);

  // A partially annotated callback still needs context. A complete annotation supplies independent evidence.
  verify(`interface State { n: number }
interface Action<S, P> { run: (state: S, p: P) => S }
declare function create<S, P>(tag: P, cb: (s: S, p: P) => S): Action<S, P>;
declare function rest<S>(s: S, ...handlers: Action<S, any>[]): void;
declare const init: State;
rest(init, create(1, (s, p) => ({ n: 1, extra: 2 })));
rest(init, create(1, (s, p: number) => ({ n: 1, extra: 2 })));
rest(init, create(1, (s: State, p) => ({ n: 1, extra: 2 })));
rest(init, create(1, (s: State, p: number) => ({ n: 1, extra: 2 })));
rest(init, create(1, (s: State & { extra: number }, p) => ({ n: 1, extra: 2 })));
rest(init, create(1, (s, p) => ({ extra: 1 })));
rest(init, create(1, (s, p) => ({ n: "x", extra: 1 })));
rest(init, create(1, (s: State, p) => ({ n: "x" })));
rest(init, create(1, (s: State, p: number) => ({ n: "x" })));
const invalid: Action<State, number> = create(1, (s: State, p: number) => ({ n: 1, extra: 2 }));`, [2345, 2345, 2741, 2322, 2345, 2345, 2322]);
});
