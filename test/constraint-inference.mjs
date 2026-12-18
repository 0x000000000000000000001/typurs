import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-mapped-bounds-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext', '--noEmit'];
function verify(source, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  assert.equal(actual.status, codes.length ? 2 : 0);
}

try {
  verify(`type Copy<T> = { [K in keyof T]: T[K] };
type Mutable<T> = { -readonly [K in keyof T]: T[K] };
type Need<T extends [string, ...string[]]> = T;
type BadReadonly<T extends readonly [string, ...string[]]> = Need<Copy<T>>;
type BadEmpty<T extends string[]> = Need<Mutable<T>>;
type Valid<T extends readonly [string, ...string[]]> = Need<Mutable<T>>;
type NeedString<T extends string[]> = T;
type Item<T> = { value: T };
type Unbox<T> = { [K in keyof T]: T[K] extends Item<infer V> ? V : never };
type Nested<T extends Item<string>[]> = NeedString<Copy<Unbox<T>>>;
type Invalid<T extends Item<number>[]> = NeedString<Copy<Unbox<T>>>;`, [2344, 2344, 2344]);

  verify(`type Copy<T> = { [P in keyof T]: T[P] };
type Identity<X> = X;
type Alias<T> = Identity<{ [P in keyof T]: T[P] }>;
type Dictionary<T extends Record<PropertyKey, number>> = T;
type Accepted<T extends Record<string, number>> = Dictionary<Copy<T>>;
type Intersection<T extends Record<string, number>> = Dictionary<Alias<T & { id: 1 }>>;
type Wrong<T extends Record<string, string>> = Dictionary<Alias<T & { id: 1 }>>;
type NoIndex<T extends { id: number }> = Dictionary<Copy<T & { x: 2 }>>;
type WrongSymbol<T extends { [p: string]: number, [s: symbol]: string }> = Dictionary<Copy<T>>;
type Optional<T extends Record<string, number>> = Dictionary<{ [P in keyof T]?: T[P] }>;
type Fixed<T> = Dictionary<{ [P in keyof T]: number }>;
type Mixed<T extends Record<string, number>> = Dictionary<{ [P in keyof T]: T[P] | 2 }>;
type Renamed<T> = Dictionary<{ [P in keyof T]: P }>;`, [2344, 2344, 2344, 2344, 2344]);

  verify(`type Optional<T, A extends Partial<T> = {}> = A;
type Custom<T, A extends { [P in keyof T]?: false } = {}> = A;
type Flags<T, A extends Partial<T> & { [k: string]: any } = {}> = A;
type NeedsId<T, A extends Partial<T> & { id: number } = {}> = A;
type Plain<T, A extends { [P in keyof T]: T[P] } = {}> = A;
type RequiredProps<T, A extends Required<Partial<T>> = {}> = A;
type Concrete<T extends Partial<number> = {}> = T;`, [2344, 2344, 2344, 2344]);

  // Each assignment occupies its own line. The paired run also checks
  // which of the combinations fail, including their diagnostic sites.
  const cases = [];
  for (const bound of ['string[]', 'readonly string[]', '[string, ...string[]]',
    'readonly [string, ...string[]]', '[number]', '[string,string?]',
    '[string] | [number]', '[string] | readonly [string]']) {
    for (const result of ['string[]', 'readonly string[]', '[string, ...string[]]', '[number]', '(string|undefined)[]']) {
      for (const member of ['[K in keyof T]: T[K]', '-readonly [K in keyof T]: T[K]',
        'readonly [K in keyof T]: T[K]', '[K in keyof T]?: T[K]', '[K in keyof T]-?: T[K]',
        '[K in keyof T]: T[K] | 2', '[K in keyof T]: string', '[K in keyof T]: number']) {
        cases.push(`function case${cases.length}<T extends ${bound}>(x: { ${member} }) { const y: ${result} = x; }`);
      }
    }
  }
  verify(cases.join('\n'), Array(243).fill(2322));
  const dictionaries = [];
  for (const bound of ['Record<string,number>', 'Record<string,string>', 'Record<string,unknown>',
    'Record<number, number>', 'Record<PropertyKey, number>', '{x:number}', 'Record<string,number>&{id:1}',
    'Record<string,number>|Record<string,string>', 'Record<string, number | undefined>',
    '{[k:string]:number,[s:symbol]:string}']) {
    for (const member of ['[K in keyof T]: T[K]', '-readonly [K in keyof T]: T[K]',
      'readonly [K in keyof T]: T[K]', '[K in keyof T]?: T[K]', '[K in keyof T]-?: T[K]',
      '[K in keyof T]: T[K] | 2', '[K in keyof T]: T[K] & 2', '[K in keyof T]: string',
      '[K in keyof T]: number', '[K in keyof T]: K']) {
      for (const result of ['number', 'string', 'number|undefined', 'unknown', 'PropertyKey']) {
        dictionaries.push(`function case${dictionaries.length}<T extends ${bound}>(x: { ${member} }) { const y: Record<PropertyKey, ${result}> = x; }`);
      }
    }
  }
  verify(dictionaries.join('\n'), Array(236).fill(2322));
  console.log('Generic mapped constraints, ' + cases.length + ' sequence and ' + dictionaries.length + ' dictionary assignments passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
