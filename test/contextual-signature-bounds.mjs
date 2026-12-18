import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('contextual-signature-bounds', verify => {
  // The positive branch narrows the original type, including a projected property.
  verify(`type Fn = (...args: any[]) => any;
type E<T> = Parameters<Extract<T, Fn>>;
type R<T> = ReturnType<Extract<T, Fn>>;
type O<T, K extends keyof T> = Parameters<Extract<T[K], Fn>>;
type C<T> = Parameters<T extends Fn ? T : never>;
type D<T> = Parameters<T extends Fn ? T : string>;
type F<T> = Parameters<T extends string ? () => number : (x: T) => string>;
type Bad<T> = Parameters<Extract<T, number>>;
type Bad2<T> = Parameters<Exclude<T, Fn>>;
type Bad3<T> = Parameters<Extract<T, Fn | number>>;
type Good<T> = Parameters<Extract<T, Fn | (() => string)>>;
type Choice<T> = T extends Fn ? T : never;
type Alias<T> = Parameters<Choice<T>>;
const yes: E<((n: number) => string) | null> = [1];
const nope: E<((n: number) => string) | null> = ["a"];
const value: R<((n: number) => string) | undefined> = 42;`, [2344, 2344, 2344, 2344, 2322, 2322]);

  // Call and construct signatures stay separate in deferred conditionals.
  verify(`type Factory = abstract new (...values: any[]) => unknown;
type Args<T> = ConstructorParameters<Extract<T, Factory>>;
type Out<T> = InstanceType<Extract<T, Factory>>;
type Bad<T> = ConstructorParameters<Extract<T, () => string>>;
type Wrong<T> = InstanceType<T extends Factory ? T : {}>;
type Mixed<T> = InstanceType<T extends Factory ? T : new () => Date>;
declare class Host {
  constructor(id: string);
  value: number;
}
const a: Args<typeof Host | undefined> = ["ok"];
const b: Args<typeof Host | null> = [1];
const c: number = (null! as Out<typeof Host | null>).value;
const d: string = (null! as Out<typeof Host | null>).value;`, [2344, 2344, 2322, 2322]);

  // Only a homomorphic map can assume that each tuple member is an element.
  verify(`type Tuple<T> = readonly [T, ...T[]];
type A<T, S extends readonly (keyof T)[]> = { [K in keyof S]: T[S[K]] };
type B<T, S extends readonly [keyof T, ...(keyof T)[]]> = { [K in keyof S]: T[S[K]] };
type C<T, S extends Tuple<keyof T>> = { [K in keyof S]: T[S[K]] };
type D<T, S extends Tuple<keyof T & string>> = { [K in keyof S]: T[S[K]] };
type E<T, S extends Tuple<string>> = { [K in keyof S]: T[S[K]] };
type F<T, S extends Tuple<keyof T>, K extends keyof S> = T[S[K]];
type G<T, S extends Tuple<keyof T>, K extends number> = T[S[K]];
type H<T, S extends Tuple<keyof T>> = T[S[keyof S]];
type I<T, S extends Tuple<keyof T>> = T[S[number]];
type J<T, S extends { tag: keyof T }> = { [K in keyof S]: T[S[K]] };
type K<T, S extends Record<string, keyof T>> = { [K in keyof S]: T[S[K]] };
type L<T, S extends readonly [keyof T, string]> = { [K in keyof S]: T[S[K]] };
type M<T, S extends readonly [keyof T, (keyof T)?]> = { [K in keyof S]: T[S[K]] };
type N<T, S extends readonly (keyof T)[]> = { [K in keyof S as K]: T[S[K]] };
type O<T, S extends readonly (keyof T)[]> = { [K in keyof S as "x"]: T[S[K]] };
type P<T, S extends readonly (keyof T)[]> = { [K in keyof S]: { prop: T[S[K]] } };`, [2536, 2536, 2536, 2536, 2536, 2536, 2536, 2536]);

  // Each key supplies a different listener context, including user-defined events.
  verify(`type Tuple<T> = readonly [T, ...T[]];
declare function bind<T extends EventTarget, K extends Tuple<keyof T & \`on\${any}\`>>(
  target: T,
  bindings: {
    [I in keyof K]: {
      type: K[I];
      listener: (arg: Parameters<Extract<T[K[I]], (...args: any[]) => any>>[0]) => void;
    };
  }
): K;
declare const btn: HTMLButtonElement;
const names = bind(btn, [
  { type: "onclick", listener: event => event.preventDefault() },
  { type: "onkeydown", listener: event => event.preventDefault() }
]);
const first: "onclick" = names[0];
const second: "onkeydown" = names[1];
const wrong: "onkeyup" = names[0];
bind(btn, [{ type: "bad", listener: event => {} }]);
bind(btn, [{ type: "onclick", listener: event => event.missing }]);
bind(btn, [
  { type: "onclick", listener: event => event.clientX },
  { type: "onkeydown", listener: event => event.key }
]);
bind(btn, [
  { type: "onclick", listener: event => event.key },
  { type: "onkeydown", listener: event => event.clientX }
]);
declare const custom: EventTarget & { onone: (ev: number) => void; ontwo: ((ev: string) => void) | null };
bind(custom, [
  { type: "onone", listener: v => v.toFixed() },
  { type: "ontwo", listener: v => v.length }
]);
bind(custom, [
  { type: "onone", listener: v => v.toUpperCase() },
  { type: "ontwo", listener: v => v.toFixed() }
]);`, [2322, 2322, 2339, 2339, 2339, 2339, 2551]);

  // DOM methods preserve their parameter types, optional options and return values.
  verify(`declare const target: EventTarget, btn: HTMLButtonElement, ev: Event;
const et: EventTarget = btn;
const fromNode: EventTarget = document;
const fromWindow: EventTarget = window;
const invalid: EventTarget = {};
const created = new EventTarget();
const ok: boolean = created.dispatchEvent(ev);
const wrong: number = created.dispatchEvent(ev);
created.dispatchEvent(4);
btn.addEventListener("custom", e => e.preventDefault());
target.addEventListener("custom", e => e.missing);
target.addEventListener("custom", undefined);
target.addEventListener("custom", null, { once: true });
target.removeEventListener("custom", null, { once: true });
const recv: EventTarget | null = ev.target;
const failure: EventTarget = ev.target;
alert();
alert("hello");
alert(1);
window.alert();
alert("x", "y");
const rtn: number = alert("x");`, [2739, 2322, 2345, 2339, 2345, 2353, 2322, 2554, 2322]);

  // Type parameters and local values can shadow library declarations.
  verify(`type Fn = (...args: any[]) => any;
type Project<T> = T extends Fn ? T : never;
type Alias<X> = ReturnType<Project<X>>;
type Read<T> = Parameters<T extends Fn ? T : never>;
type ReadBad<T> = Parameters<T extends Fn ? { x: T } : never>;
type Fake<T> = T extends infer T ? T : never;
type Bad<T> = Parameters<Fake<T>>;
function shadow<EventTarget>(x: EventTarget) {
  x.dispatchEvent(new Event("ok"));
}
function alertShadow(alert: (x: number) => void) {
  alert("text");
}
function shadowed<E>(target: E) {
  type Keys<E> = { [K in keyof E]: E[K] };
  const a: Keys<E> = target;
}
const ev = new Event("changed", { bubbles: true });
const missing = new Event();
new Event("x", { composed: "yes" });
new EventTarget().dispatchEvent(ev);`, [2344, 2344, 2339, 2345, 2554, 2322]);

  // Array constraints and forwarded tuple maps preserve per-property types outside the DOM.
  verify(`declare function map<T, K extends readonly (keyof T)[]>(
  input: T,
  ops: { [I in keyof K]: { key: K[I]; op: (v: T[K[I]]) => void } }
): K;
declare const row: { x: number; y: string };
const result = map(row, [
  { key: "x", op: n => n.toFixed() },
  { key: "y", op: s => s.length }
]);
const invalid = map(row, [
  { key: "x", op: n => n.toUpperCase() },
  { key: "y", op: s => s.toFixed() }
]);
const first: "x" = result[0];
const wrong: "y" = result[0];
const bad = map(row, [{ key: "bad", op: n => n }]);
type Bound<T> = readonly [keyof T, ...(keyof T)[]];
type Ops<T, K extends Bound<T>> = { [P in keyof K]: { key: K[P]; effect: (x: T[K[P]]) => void } };
declare function exec<T, K extends Bound<T>>(row: T, ops: Ops<T, K>): K;
const r = exec(row, [{ key: "y", effect: x => x.length }]);
const e = exec(row, [{ key: "x", effect: x => x.toUpperCase() }]);
const first2: "y" = r[0];
const wrong2: "x" = r[0];`, [2339, 2551, 2322, 2322, 2339, 2322]);

  // A constructor supplies the eventual element type of a conditional rest or array parameter.
  verify(`declare class Component<P> {
  constructor(props: P);
}
interface Factory<P = {}> {
  new (props: P): Component<P>;
}
type Children<P> = P extends { children?: infer C } ? (C extends any[] ? C : C[]) : unknown;
declare function render<P extends {}>(factory: Factory<P>, ...children: Children<P>): P;
declare function render2<P extends {}>(factory: Factory<P>, children: Children<P>): P;
type Props = { children: (id: number) => string };
class Btn extends Component<Props> {}
declare const Btn2: Factory<Props>;
declare class Btn3 {
  constructor(p: Props);
}
const a = render(Btn, n => n.toFixed());
const b = render2(Btn, [n => n.toFixed()]);
const c = render(Btn2, n => n.toFixed());
const d = render2(Btn2, [n => n.toFixed()]);
const e = render(Btn3, n => n.toFixed());
const f = render2(Btn3, [n => n.toFixed()]);
const aa: Props = a;
const bad = render(Btn, n => n.toUpperCase());
const wrong = render2(Btn, [n => n]);`, [2339, 2322]);

  // Each callback is checked against the instantiated parameter at its own position.
  verify(`type Children<P> = P extends { child: infer C } ? C[] : never;
declare function render<P>(props: P, ...children: Children<P>): void;
declare function list<P>(props: P, children: Children<P>): void;
declare const x: { child: (s: string) => number };
render(x, s => s.length);
render(
  x,
  s => s.length,
  t => t.toFixed()
);
render(x, s => s);
list(x, [s => s.length]);
list(x, [s => s.toFixed()]);
list(x, [s => s]);`, [2551, 2322, 2551, 2322]);

  // Nested binders must not reuse evidence for a different key or owner.
  verify(`type A<T, S extends readonly (keyof T)[]> = { [K in keyof S]: { cb: <K extends keyof S>(a: T[S[K]]) => void } };
type B<T, S extends readonly (keyof T)[]> = { [K in keyof S]: { cb: <V>(a: T[S[K]]) => void } };
type C<T, S extends readonly (keyof T)[]> = { [K in keyof S]: { cb: <T>(a: T[S[K]]) => void } };
type E<T, S extends readonly (keyof T)[]> = { [K in keyof S]: { cb: <V extends keyof S>(a: T[S[V]]) => void } };
type G<T, S extends readonly (keyof T)[]> = { [K in keyof S]: { cb: <K extends number>(a: T[S[K]]) => void } };`, [2536, 2536, 2536]);
});
