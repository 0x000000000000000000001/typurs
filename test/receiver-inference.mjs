import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const oracle = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-receiver-inference-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--target', 'esnext'];

// Propagate a callback's type parameters through two curried factories.
// Both returned functions still depend on the receiver of the property.
function api(annotated, reversed) {
  const calls = [
    'export const parent = base.f(1);',
    'export const derived = child.f("key");',
    'export const first = inner.convert(100);',
    'export const second = outer.convert(100);',
  ];
  if (reversed) calls.reverse();
  return `declare function lift<M>(): <I>(f: (x: I) => I) => (x: I) => M;
export class Base {
  f${annotated ? ': <T>(x: T) => this' : ''} = lift<this>()(<T>(x: T) => x);
}
export class Child extends Base { key!: number; }
declare const base: Base, child: Child;
type Result<T, M> = M extends { _type: infer X } ? { value: T; tag: X } : { value: T; tag: never };
type ProxyMap<S> = { [K in keyof S]: (S & { _type: S })[K] };
declare const make: <M>() => <P extends readonly any[], R>(
  fn: (...xs: P) => R
) => (...xs: P) => Result<R, M>;
export class Host {
  convert${annotated ? ': <N extends number>(n: N) => Result<N, this>' : ''} =
    make<this>()(<N extends number>(n: N) => n);
}
declare const inner: Host, outer: ProxyMap<Host>;
${calls.join('\n')}`;
}

const client = `import { Base, Child, Host, parent, derived, first, second } from "./out/api.js";
const plain: Base = parent;
const child: Child = derived;
const key: number = derived.key;
const innerTag: never = first.tag;
const outerTag: Host = second.tag;
const left: 100 = first.value;
const right: 100 = second.value;
const wrongChild: Child = parent;
const wrongKey: string = derived.key;
const wrongTag: never = second.tag;
const wrongLeft: 200 = first.value;
const wrongRight: 200 = second.value;
const wrongReceiver: string = second.tag;
const again: 17 = second.tag.convert(17).value;
second.tag.convert(false);`;
const expected = {
  status: 2,
  diagnostics: [
    'client.ts(9,7) TS2741', 'client.ts(10,7) TS2322', 'client.ts(11,7) TS2322',
    'client.ts(12,7) TS2322', 'client.ts(13,7) TS2322', 'client.ts(14,7) TS2322',
    'client.ts(16,20) TS2345',
  ].sort(),
};

function emit(path, annotated, reversed) {
  rmSync(join(cwd, 'out'), { recursive: true, force: true });
  writeFileSync(join(cwd, 'api.ts'), api(annotated, reversed));
  const args = [...flags, '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', 'out'];
  const built = check({ path, args }, cwd, 'api.ts').result;
  assert.deepEqual(built, { status: 0, diagnostics: [] });
  return readFileSync(join(cwd, 'out/api.d.ts'), 'utf8');
}

function consume(path) {
  return check({ path, args: [...flags, '--noEmit'] }, cwd, 'client.ts').result;
}

try {
  writeFileSync(join(cwd, 'client.ts'), client);
  for (const reversed of [false, true]) {
    // Expose order-dependent inference without making it a requirement
    // for other versions of the reference compiler.
    if (oracle && process.argv.includes('--inspect')) {
      for (const [label, path] of [['typurs', cli], ['TS7', oracle]]) {
        const text = emit(path, false, reversed);
        const typeOf = name => text.match(new RegExp('const ' + name + ': (\\w+);'))?.[1];
        const parent = typeOf('parent'), derived = typeOf('derived');
        assert.ok(parent && derived, text);
        console.log(label, reversed ? 'Child first' : 'Base first', { parent, derived });
      }
    }
    // Explicit signatures are stable in TS7. Use them as the oracle even
    // when the implementation infers the signatures from initializers.
    if (oracle) {
      const text = emit(oracle, true, reversed);
      assert.deepEqual(consume(oracle), expected, text);
    }
    for (const annotated of [false, true]) {
      const text = emit(cli, annotated, reversed);
      if (oracle) assert.deepEqual(consume(oracle), expected, text);
      assert.deepEqual(consume(cli), expected, text);
    }
  }
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
