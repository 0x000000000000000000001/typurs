import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-conditional-cache-'));

function run(bin, enabled, verify) {
  const args = ['--strict', '--ignoreConfig', '--pretty', 'false', '--noEmit', '--target', 'esnext',
    '--module', 'esnext', '--moduleDetection', 'force', 'alpha.ts', 'beta.ts'];
  const proc = spawnSync(bin, args, {
    cwd, encoding: 'utf8', timeout: 15000,
    env: { ...process.env, TYPURS_JOBS: '1', TYPURS_RESOLUTION_CACHE: enabled ? '1' : '0',
      TYPURS_VERIFY_COMPARISONS: verify ? '1' : '0' },
  });
  assert.ifError(proc.error);
  assert.equal(proc.status, 2, proc.stdout + proc.stderr);
  const trace = proc.stderr.match(/^typurs: verified [0-9]+ cached comparisons$/m)?.[0] ?? '';
  const output = (proc.stdout + proc.stderr.replace(trace, '')).trim();
  const errors = [...output.matchAll(/([\w.-]+\.ts\(\d+,\d+\)): error (TS\d+):/g)]
    .map(([, pos, code]) => pos + ' ' + code).sort();
  return { errors, output, trace };
}

try {
  // Each file binds the same names to different types. Within each scope
  // vary the subject and pattern separately before reusing earlier pairs.
  for (const [file, a, b] of [['alpha', '"a"', '"b"'], ['beta', '2', '1']]) {
    const lines = [
      'interface Item<T> { tag: T; read: (arg: T) => T }',
      `interface Left { tag: ${a}; read: (arg: ${a}) => ${a} }`,
      `interface Right { tag: ${b}; read: (arg: ${b}) => ${b} }`,
      'type Match<X, K> = X extends Item<K> ? "yes" : "no";',
      'type Which<X> = X extends Item<infer V> ? V : "none";',
      'type LeftKind = Which<Left>;',
      'type RightKind = Which<Right>;',
      'const left: Match<Left, LeftKind> = "yes";',
      'const right: Match<Right, RightKind> = "yes";',
      'const mismatch: Match<Left, RightKind> = "yes";',
      'const reverse: Match<Right, LeftKind> = "yes";',
      `const wrong: Which<Right> = ${a};`,
      'type Nested<T> = { value: Item<T> };',
      'type Wrap<T> = { value: T };',
      'type Inside<X, Y> = X extends Wrap<Item<Y>> ? 1 : 0;',
      `const fits: Inside<Nested<${a}>, ${a}> = 1;`,
      `const doesNot: Inside<Nested<${a}>, ${b}> = 1;`,
    ];
    for (let i = 0; i < 16; ++i) lines.push(`const sample${i}: Which<Left> = ${a};`);
    // Recursive tuple-depth conditional over mutually recursive interfaces must
    // preserve identical expansion depth across cached and uncached runs.
    lines.push(
      'type Boxed<T extends object = object> = { value: T };',
      'interface NodeA { next: Boxed<NodeB>; id: string }',
      'interface NodeB { next: Boxed<NodeA>; id: string }',
      'interface Root { a: Boxed<NodeA>; b: Boxed<NodeB> }',
      'type Join<K, P> = K extends string ? P extends string ? `${K}${"" extends P ? "" : "."}${P}` : never : never;',
      'type DeepKeys<T, N extends number, D extends number[] = []> = N extends D["length"] ? never : T extends Boxed ? DeepKeys<T["value"], N, D> : T extends object ? { [K in keyof T]: T[K] extends object ? K extends string ? `${K}` | Join<`${K}`, DeepKeys<T[K], N, [1, ...D]>> : never : never }[keyof T] : never;',
      'type AllDeep<T, N extends number = 4> = DeepKeys<T, N> extends infer R ? R : never;',
      'type UseDeep<T extends object, K extends AllDeep<T, 4> = never> = [T, K];',
      'declare let deep0: UseDeep<Root>;',
      'declare let deep4: UseDeep<Root, "a.next.next.next">;',
      'declare let deepBad: UseDeep<Root, "a.next.next.next.next">;'
    );
    writeFileSync(join(cwd, file + '.ts'), lines.join('\n') + '\n');
  }
  const uncached = run(cli, false, true);
  const ordinary = run(cli, true, false);
  const checked = run(cli, true, true);
  assert.equal(ordinary.output, uncached.output);
  assert.equal(checked.output, uncached.output);
  assert.equal(uncached.trace, '');
  assert.equal(ordinary.trace, '');
  assert.match(checked.trace, /^typurs: verified [1-9]\d* cached comparisons$/);
  assert.equal(ordinary.errors.length, 10, ordinary.output);
  if (reference) assert.deepEqual(ordinary.errors, run(reference, false, false).errors);
  console.log('Conditional comparisons checked across scopes, subjects, nested arguments and cache modes');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
