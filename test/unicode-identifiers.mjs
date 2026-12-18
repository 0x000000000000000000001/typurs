import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-identifiers-'));
const put = (name, text) => writeFileSync(join(cwd, name), text);
const raw = String.raw;

function run(bin, args, expected = 0) {
  const options = ['--strict', '--ignoreConfig', '--target', 'esnext', '--module', 'esnext', '--pretty', 'false'];
  const proc = spawnSync(bin, [...options, ...args], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  const output = proc.stdout + proc.stderr;
  assert.equal(proc.status, expected, output);
  return [...output.matchAll(/\((\d+),(\d+)\): error TS(\d+): ([^\r\n]*)/g)].map(m => {
    const location = m.slice(1, 4).map(Number);
    return location[2] === 2552 ? [...location, m[4]] : location;
  });
}

function check(source, codes, flags = []) {
  put('case.mts', source);
  const args = ['--noEmit', ...flags, 'case.mts'];
  const actual = run(cli, args, codes.length ? 2 : 0);
  assert.deepEqual(actual.map(d => d[2]), codes, source);
  if (reference) assert.deepEqual(actual, run(reference, args, codes.length ? 2 : 0), source);
}

try {
  // Unicode 15.1 admits both middle dots in continuations, including
  // escapes, and the first ideograph of CJK Extension I at the start.
  check('const a・b = 1, a･c = 2, 𮯰 = 3; a・b + a･c + 𮯰;', []);
  check(raw`const a\u30fbb = 1, c\uff65d = 2; a・b + c･d;`, []);
  // U+1C89 first appeared in 16.0.
  check('Ᲊ', [1127]);

  // Check spelling at a read, a write and inside a nested scope.
  // Case changes cost less than replacing a letter.
  check(`declare function schedule(s: string): void;
declare const p: number, innerValue: number;
class Listener {}
schedulee("task");
SCHEDULE("task");
innervalue;
P;
q;
new Listner();
consolee.log(Maths.min(12, 15));
new TypError("invalid");
function withLocal(innerCount: number) {
  return innerCont + innerValue;
}
let greeting = 1;
greeeting = 0;
const abcd = 2;
acbd;
ab;
const π = 3;
Π;
const same = 4;
const some = 5;
sme;`, [2552, 2552, 2552, 2552, 2304, 2552, 2552, 2552, 2552, 2552, 2552, 2304, 2304, 2552, 2552]);
  check(`type Alias = string;
interface Widget {}
const values = [number, boolean, string, unknown, never, any, Alias];
new Widget();
function asValue<T>() { return T; }
const options = { Alias };`, Array(10).fill(2693));
  check('function f(number: number) { return number; } const string = 1; const value = string;', []);
  check('const spelling = 0; const result = { spellingg, nonexistent };', [2552, 18004]);
  // The reference compiler screens candidates by UTF-8 byte length.
  // Diagnostic columns remain UTF-16 offsets, even for astral names.
  check(`declare const αρχή: number, Àlpha: string, 𐐀: number;
αρχΉ; Àzlpphha; 𐐨;`, [2304, 2552, 2304]);
  if (reference) {
    // Vary the position of each edit. Distinct from the hand-written
    // cases above, TS7 decides whether the compiler should offer a hint.
    const symbols = ['saveDocument', 'maybeValue', 'lastStage', 'customerCode',
      'accountId', 'WidgetState', 'formatRequest', 'αρχή', 'Àlpha', '𐐀elta'];
    const variants = new Set();
    for (const word of symbols) {
      const points = Array.from(word);
      for (const [i, letter] of points.entries()) {
        for (const replacement of ['', letter.repeat(2), 'z' + letter, 'X', letter.toUpperCase(), letter.toLowerCase()]) {
          const typo = points.with(i, replacement).join('');
          if (!symbols.includes(typo)) variants.add(typo);
        }
      }
    }
    const declarations = symbols.map(name => `declare const ${name}: number;`);
    put('variants.mts', [...declarations, ...Array.from(variants, name => name + ';')].join('\n'));
    const args = ['--noEmit', 'variants.mts'];
    const expected = run(reference, args, 2);
    assert.equal(expected.length, variants.size);
    assert.deepEqual(run(cli, args, 2), expected);
    console.log(`Matched ${variants.size} generated spelling diagnostics`);
  }
  put('hints.mts', 'export const αρχή = 1, Àlpha = 2;');
  check('import { αρχΉ, Àzlpphha } from "./hints.mjs";', [2305, 2724]);
  check('enum private {} enum package {} enum yield {} enum interface {} enum let {}',
    [1214, 1214, 1214, 1214, 1214]);
  check(raw`const \u{0061} = 2; const a = 1;
enum X { \u0041, "A" }`, [2451, 2451, 2300, 2300]);
  check(raw`const \u{10400} = 2; const 𐐀 = 4;`, [2451, 2451]);
  check(raw`const a\u200Cb = 1; const other = ab;`, [2304]);
  check(raw`const t\u0079pe = 1; const v = t\u0079pe; const o = { \u0069f: v }; o.if;`, []);
  for (const flags of [[], ['--noCheck']]) {
    check(raw`\u0076ar x = 1;
async function f() { \u0061wait 12; }
function *gen() { \u0079ield 12; }
typ\u{0065} T = number;`, [1260, 1260, 1260, 1260], flags);
    check(raw`const ok = tr\u0075e; const s = typ\u0065of ok;`, [1260, 1260], flags);
  }

  put('api.mts', raw`export const \u0061 = 2;
const a\u{0061} = 4;
const \u{10400} = 3;
type typ\u0065 = number;
export const s: type = a + aa + 𐐀;
export const prop = { def\u0061ult: s, 'back\\slash': 3 };
export enum \u0045 {
  \u0041 = 4, 'gold \u2730', 'back\\slash', '\u{1D400}' = 9,
}`);
  for (const [bin, dir] of [[cli, 'out'], [reference, 'ref']]) {
    if (!bin) continue;
    run(bin, ['--declaration', '--outDir', dir, 'api.mts']);
    const api = await import(pathToFileURL(join(cwd, dir, 'api.mjs')));
    assert.equal(api.s, 9);
    assert.equal(api.prop.default, 9);
    assert.equal(api.E.A, 4);
    assert.equal(api.E[5], 'gold ✰');
    assert.equal(api.E[6], raw`back\slash`);
    assert.equal(api.E['𝐀'], 9);
    put('use.mts', raw`import { a, prop, E } from "./${dir}/api.mjs";
const two: 2 = a;
const n: number = prop['back\\slash'];
const ok: E.A = E.\u0041;
const read: number = E["back\\slash"] + E["gold ✰"] + E["𝐀"];`);
    run(reference || cli, ['--noEmit', 'use.mts']);
  }
  console.log('Spelling suggestions, escaped identifiers, keywords, enum values and declaration consumers passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
