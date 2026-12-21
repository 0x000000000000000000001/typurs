import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const typurs = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const tsc = resolve(fileURLToPath(new URL('../tools/.cache/tsc', import.meta.url)));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-splitcheck-'));

function write(dir, file, source) {
  mkdirSync(dirname(join(dir, file)), { recursive: true });
  writeFileSync(join(dir, file), source);
}

function normalize(text) {
  return text
    .split('\n')
    .filter(l => /error TS\d+:/.test(l))
    .map(l => {
      const m = l.match(/([^/\\(]+\.ts)\((\d+),(\d+)\): error (TS\d+):/);
      return m ? `${m[1]}(${m[2]},${m[3]}): ${m[4]}` : l.trim();
    });
}

function checkCase(name, files, extraFlags = []) {
  const dir = join(cwd, name);
  for (const [f, src] of Object.entries(files)) write(dir, f, src);
  const tsconfig = {
    compilerOptions: {
      strict: true,
      target: 'es2022',
      module: 'nodenext',
      moduleResolution: 'nodenext',
      noEmit: true,
    },
    files: Object.keys(files),
  };
  write(dir, 'tsconfig.json', JSON.stringify(tsconfig));
  const args = ['-p', join(dir, 'tsconfig.json'), '--noEmit', '--incremental', 'false', '--pretty', 'false', ...extraFlags];
  const rTsc = spawnSync(tsc, args, { encoding: 'utf8', timeout: 15000 });
  const rTyp = spawnSync(typurs, args, { encoding: 'utf8', timeout: 15000 });
  assert.ifError(rTsc.error);
  assert.ifError(rTyp.error);
  const eTsc = normalize(rTsc.stdout + rTsc.stderr);
  const eTyp = normalize(rTyp.stdout + rTyp.stderr);
  assert.deepEqual(eTyp, eTsc, `${name} mismatch:\ntypurs:\n${rTyp.stdout}${rTyp.stderr}\ntsc:\n${rTsc.stdout}${rTsc.stderr}`);
  assert.equal(rTyp.status === 0, rTsc.status === 0, `${name} exit code mismatch: typurs=${rTyp.status} tsc=${rTsc.status}`);
}

try {
  // 1. Multi-file chain with annotated arrow functions (valid + errors in both provider and consumer)
  checkCase('multifile-chain', {
    'a.ts': `
      export interface Box { value: number }
      export const makeA = (x: number): Box => ({ value: x });
      export const brokenA = (x: number): Box => ({ value: "nope" });
      export const asyncA = async ({ a, b }: { a: number; b: string }): Promise<string> => b + a;
      export const asyncBad = async (x: number): Promise<number> => "bad";
      export const genericA = <T extends object>(x: T): T => x;
      export const typedFn: (n: number) => string = (n) => n;
      export function declOk(a: number, b: string): string { return b + a; }
      export function declBad(a: number): number { return "wrong"; }
    `,
    'b.ts': `
      import { makeA, brokenA, asyncA, genericA, typedFn, declOk } from './a.js';
      export const useOk = (x: number): number => makeA(x).value + brokenA(x).value;
      export const useBad = (x: string): number => makeA(x).value;
      export const useAsync = async (): Promise<string> => await asyncA({ a: 1, b: "ok" });
      export const useGen = (): { k: number } => genericA({ k: 1 });
      export const useTyped = (): string => typedFn(42);
      export const useDecl = (): string => declOk(1, "x");
    `,
  });

  // 2. Overloaded function declarations with deferred implementation body
  checkCase('overloads', {
    'o.ts': `
      export function fmt(x: number): string;
      export function fmt(x: string): number;
      export function fmt(x: number | string): string | number {
        if (typeof x === "number") return String(x);
        return x.length;
      }
      export function badOverload(x: number): string;
      export function badOverload(x: number): number {
        return x;
      }
      export const c1 = (x: number): string => fmt(x);
      export const c2 = (x: string): number => fmt(x);
      export const c3 = (x: boolean): string => fmt(x);
    `,
  });

  // 3. @ts-expect-error inside deferred function body (both used and unused)
  checkCase('directives', {
    'd.ts': `
      export const f1 = (x: number): number => {
        // @ts-expect-error intentional string return
        return "bad";
      };
      export const f2 = (x: number): number => {
        // @ts-expect-error unused directive
        return x + 1;
      };
      export const f3 = (x: number): number => x;
      export const f4 = (x: number): string => x;
    `,
  });

  // 4. typeof query referencing deferred annotated const and function
  checkCase('typeof-query', {
    'q.ts': `
      export type F1 = typeof fn1;
      export type F2 = typeof fn2;
      export const fn1 = (x: number): string => String(x);
      export function fn2(a: string): number { return a.length; }
      export const bad1: F1 = (x: string) => x;
      export const bad2: F2 = (a: number) => a;
      export const ok1: F1 = (x: number) => String(x);
      export const ok2: F2 = (a: string) => a.length;
    `,
  });

  // 5. TDZ 2448 / 2454 interaction across deferred functions and top-level const
  checkCase('tdz-order', {
    't.ts': `
      export const early = (): number => later;
      export const f1 = (x: number): number => { return x; };
      export const f2 = (x: number): number => { return "bad"; };
      const v: number = later;
      const later = 42;
      export const f3 = (x: number): number => v + early();
    `,
  });

  // 6. Named function expression, type predicate, invalid async return, concise arrow
  checkCase('special-forms', {
    's.ts': `
      export const isNum = (x: unknown): x is number => typeof x === "number";
      export const badGuard = (x: unknown): x is number => "not-bool";
      export const namedFn = function rec(n: number): number { return n <= 0 ? 1 : rec(n - 1); };
      export const namedBad = function rec2(n: number): number { return "no"; };
      export const badAsync = async (x: number): number => x;
      export const useGuard = (x: unknown): number => isNum(x) ? x + 1 : 0;
    `,
  });

  // 7. Destructured parameter with explicit object type and trailing return mismatch
  checkCase('destructured-params', {
    'p.ts': `
      export const f1 = ({ a, b }: { a: number; b: string }): string => b.repeat(a);
      export const f2 = ({ a, b }: { a: number; b: string }): number => b;
      export const f3 = ([x, y]: [number, string]): string => y + x;
      export const f4 = (...xs: number[]): number => xs.length;
      export const f5 = (...xs: number[]): string => xs.length;
    `,
  });

  // 8. Duplicate const names & var hoisting fallback
  checkCase('var-hoist-fallback', {
    'v.ts': `
      export const readEarly = (): number => hoisted;
      export const f1 = (x: number): number => x + 1;
      export const f2 = (x: number): number => "bad";
      var hoisted = 10;
      export const f3 = (x: number): number => hoisted + x;
    `,
  });

  // 9. Declaration emit parity with splitcheck active
  checkCase('declarations-emit', {
    'e.ts': `
      export const a = (x: number): string => String(x);
      export const b = async (x: string): Promise<number> => x.length;
      export function c<T>(x: T): T[] { return [x]; }
      export const d = (x: number): number => a(x).length + c(x).length;
    `,
  }, ['--declaration']);

  console.log('splitcheck differential tests passed (9 scenarios)');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
