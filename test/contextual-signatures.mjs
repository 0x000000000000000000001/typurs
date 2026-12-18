import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-contextual-signatures-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit'];

function verify(source, codes = []) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const run = path => check({ path, args }, cwd, 'case.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  const observed = actual.diagnostics.map(d => Number(d.split(' TS')[1]));
  assert.deepEqual(observed.toSorted(), codes.toSorted(), source);
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  // Both factory calls and direct callbacks retain their inferred return types.
  verify(`interface Box<T> {
  value: T;
}
type Viewer = { read: (s: string) => Box<number> };
declare function wrap<T>(run: () => T): Box<T>;
declare function factory<A, B>(f: (input: A) => B): (input: A) => Box<B>;
declare function setup<T>(tag: T, value: Box<T>): void;
declare const hint: Viewer;
const ok: Box<Viewer> = wrap(() => ({ read: factory((name) => name.length) }));
const no: Box<Viewer> = wrap(() => ({ read: factory((name) => name.toFixed()) }));
const wrong: Box<Viewer> = wrap(() => ({ read: factory((name) => name) }));
setup(
  hint,
  wrap(() => ({ read: factory((name) => name.length) }))
);
setup(
  hint,
  wrap(() => ({ read: factory((name) => name.toFixed()) }))
);
setup(
  hint,
  wrap(() => ({ read: factory((name) => name) }))
);
const plain: Box<Viewer> = wrap(() => ({ read: (name) => ({ value: name.length }) }));
const plainBad: Box<Viewer> = wrap(() => ({ read: (name) => ({ value: name.toFixed() }) }));
const plainWrong: Box<Viewer> = wrap(() => ({ read: (name) => ({ value: name }) }));
const explicit: Box<Viewer> = wrap(() => ({ read: factory((name: number) => name) }));`, [2551, 2322, 2551, 2345, 2551, 2322, 2322]);

  // An earlier token supplies the service type while E and R remain unsolved.
  verify(`type Value<T> = (_: never) => T;
interface Effect<out T, out E = never, out R = never> {
  a: Value<T>;
  e: Value<E>;
  r: Value<R>;
}
declare function wrap<A, E, R, T>(fn: () => Generator<Effect<A, E, R>, T, never>): Effect<T, E, R>;
declare function create<A, E, R, T, Args extends Array<any>>(
  fn: (...args: Args) => Generator<Effect<A, E, R>, T, never>
): (...args: Args) => Effect<T, E, R>;
type Service = { run: (text: string) => Effect<void> };
interface Token<S> {
  value: S;
}
declare function register<S, E, R>(token: Token<S>, effect: Effect<S, E, R>): void;
declare const label: Token<Service>;
const service: Effect<Service> = wrap(function* () {
  return {
    run: create(function* (arg) {
      const txt: string = arg;
    })
  };
});
const bad: Effect<Service> = wrap(function* () {
  return {
    run: create(function* (arg) {
      const val: number = arg;
    })
  };
});
register(
  label,
  wrap(function* () {
    return {
      run: create(function* (arg) {
        const txt: string = arg;
      })
    };
  })
);
register(
  label,
  wrap(function* () {
    return {
      run: create(function* (arg) {
        const val: number = arg;
      })
    };
  })
);
register(
  label,
  wrap(function* () {
    return { run: create(function* (arg: number) {}) };
  })
);`, [2322, 2322, 2345]);

  // Conditional results can widen the service when both wrappers accept that shape.
  verify(`type Value<T> = (_: never) => T;
interface Effect<out T, out E = never, out R = never> {
  a: Value<T>;
  e: Value<E>;
  r: Value<R>;
}
type Failure<T> = [T] extends [Effect<infer A, infer E, infer R>] ? E : never;
type Need<T> = [T] extends [Effect<infer A, infer E, infer R>] ? R : never;
declare function wrap<F extends Effect<any, any, any>, T>(
  fn: () => Generator<F, T, never>
): Effect<T, Failure<F>, Need<F>>;
declare function create<F extends Effect<any, any, any>, T, Args extends Array<any>>(
  fn: (...args: Args) => Generator<F, T, never>
): (...args: Args) => Effect<T, Failure<F>, Need<F>>;
type Service = { run: (text: string) => Effect<void> };
interface Token<S> {
  value: S;
}
declare function register<S, E, R>(token: Token<S>, effect: Effect<S, E, R>): void;
declare const label: Token<Service>;
const method: Service["run"] = create(function* (arg) {
  const txt: string = arg;
});
const service: Effect<Service> = wrap(function* () {
  return {
    run: create(function* (arg) {
      const txt: string = arg;
    })
  };
});
register(
  label,
  wrap(function* () {
    return {
      run: create(function* (arg) {
        const txt: string = arg;
      })
    };
  })
);
register(
  label,
  wrap(function* () {
    return {
      run: create(function* (arg) {
        const val: number = arg;
      })
    };
  })
);
register(
  label,
  wrap(function* () {
    return {
      run: create(function* (arg) {
        return 1;
      })
    };
  })
);
register(
  label,
  wrap(function* () {
    return { run: create(function* (arg: number) {}) };
  })
);`, [2322, 2322, 2322, 2345, 2345]);

  // The same shared object candidate can come from a variable or a nested call.
  verify(`interface Box<T> {
  value: T;
}
interface Name<T> {
  key: T;
}
declare function read<T>(a: Name<T>, b: Box<T>): T;
declare function create<T>(fn: () => T): Box<T>;
declare const input: Name<{ x: string; y: number }>;
declare const fewer: Box<{ x: string }>;
declare const invalid: Box<{ x: number }>;
const viaName = read(input, fewer);
const viaCall = read(
  input,
  create(() => ({ x: "s" }))
);
const extra = read(
  input,
  create(() => ({ x: "s", y: 2, more: "yes" }))
);
const missing = read(input, invalid);
const property: number = viaCall.y;
const viaProp: number = viaName.y;
const hasExtra: string = extra.more;`, [2345, 2339, 2339, 2339]);

  // Widening a contravariant argument can break a previously valid call.
  verify(`interface Sink<in T> {
  use: (a: T) => void;
}
interface Pair<T> {
  value: T;
}
declare const narrow: Sink<{ x: string; y: number }>;
declare const wide: Sink<{ x: string }>;
declare const inWide: Pair<{ x: string }>;
declare function visit<T>(n: Sink<T>, m: Sink<T>): T;
declare function cross<T>(a: Sink<T>, b: Pair<T>): T;
const both = visit(narrow, wide);
const checked: number = both.y;
const contra = cross(narrow, inWide);`, [2345]);

  // Identity maps receive callback contexts from the bound, including through aliases.
  verify(`interface Props {
  when: (s: string) => boolean;
}
type Copy<T> = { [K in keyof T]: T[K] };
declare function setup<T extends Props>(opts: { [K in keyof T]: T[K] }): T;
declare function alias<T extends Props>(opts: Copy<T>): T;
const good = setup({ when: (name) => name.length > 0 });
const wrong = setup({ when: (arg) => arg.toFixed() });
const bad = setup({ when: (s) => s });
const okay = alias({ when: (txt) => txt.length > 2 });
const badAlias = alias({ when: (value) => value.toFixed() });
const unknown = setup({ when: (x) => true, extra: (thing) => thing });
const explicit = setup({ when: (x: number) => true });
const use: boolean = good.when("s");
const invalid: number = good.when("text");
const more = setup({ when: (arg) => true, mode: 123 });
const keep: number = more.mode;
const wrongMode: string = more.mode;
type Flag<P> = string extends keyof P ? Copy<P> : Copy<P>;
declare function deferred<P extends Props>(p: Flag<P>): void;
deferred({ when: (s) => true });`, [2551, 2322, 2551, 7006, 2322, 2322, 2322]);

  // Only the assembled object must satisfy all required properties.
  verify(`interface Config {
  mode: "dev" | "prod";
}
const single: Config = { ...{ mode: "dev" } };
const miss: Config = { ...{ mode: "bad" } };
const extra: Config = { ...{ mode: "prod", other: 2 } };
const absent: Config = { ...{ other: 1 } };
const nested: Config = { ...{ ...{ mode: "prod" } } };
const override: Config = { ...{ mode: "bad" }, mode: "dev" };
const trailing: Config = { mode: "prod", ...{ mode: "dev" } };
const deep: { key: Config } = { ...{ key: { mode: "dev" } } };
const intermediate = { mode: "dev" };
const bad: Config = { ...intermediate };
const callback: { load: (n: number) => number } = { ...{ load: (n) => n + 1 } };
const wrongCallback: { load: (n: number) => number } = { ...{ load: (n) => "wrong" } };
const wrongInner: { load: (n: number) => number } = { ...{ load: (n) => n.toUpperCase() } };
declare function setup(c: Config): void;
setup({ ...{ mode: "prod" } });
setup({ ...{ mode: "other" } });
const satisfied = { ...{ mode: "prod" } } satisfies Config;`, [2322, 2741, 2783, 2322, 2322, 2339, 2345]);

  // Specific tuple, array and overload positions retain their literal contexts.
  verify(`const t: [any] & [1] = [1];
const wrongTuple: [any] & [1] = [2];
const flipped: [1] & [any] = [1];
const ar: any[] & 1[] = [1, 1];
const arr: any[] & 1[] = [1, 2];
const rw: readonly any[] & readonly ("a" | "b")[] = ["a", "b"];
const badRead: readonly any[] & readonly ("a" | "b")[] = ["foo"];
const d: (() => { a: 1 }) & (() => { a: any }) = () => ({ a: 1 });
const e: (() => { a: any }) & (() => { a: 1 }) = () => ({ a: 1 });
const bad: (() => { a: 1 }) & (() => { a: any }) = () => ({ a: 2 });
const pairs: [any, 2] & [1, any] = [1, 2];
const badPair: [any, 2] & [1, any] = [2, 3];
const arrow: (() => { name: "a" }) & (() => { name: string }) = () => ({ name: "a" });
const mixed: any[] & [1, 2] = [1, 2];
type Handler = (arg: number) => number;
const callbacks: Handler[] & any[] = [(n) => n + 1];
const errors: Handler[] & any[] = [(n) => n.toUpperCase()];
const expected: [Handler] & [any] = [(n) => n + 1];`, [2322, 2322, 2322, 2322, 2322, 2339]);

  console.log('Contextual signatures and nested return inference passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
