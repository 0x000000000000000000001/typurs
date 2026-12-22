import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-enum-'));
function run(source, code, name = code ? 'invalid' : 'colors') {
  writeFileSync(join(cwd, name + '.mts'), source);
  const proc = spawnSync(cli, ['--noEmitOnError', '-d', name + '.mts'], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  assert.equal(proc.status, code ? 1 : 0, output || source);
  if (code) {
    assert.match(output, new RegExp('TS' + code + ':'));
    assert.ok(!existsSync(join(cwd, 'invalid.mjs')));
  } else assert.equal(output, '');
}

try {
  // Enum identity must travel with a nested property, even after several
  // re-exports, an import alias, a spread and a same-named local declaration.
  const cross = mkdtempSync(join(cwd, 'enum-identity-'));
  const crossFiles = {
    'first.ts': 'export enum Mode { Ready = "r", Stop = "s", "user mode" = "user" }',
    'second.ts': 'export enum Mode { Ready = "other", Stop = "done" }',
    'subset.ts': 'export enum Mode { Ready = "r" }',
    'barrel.ts': 'export { Mode as State } from "./first.js";',
    'data.ts': [
      'import { State as Local } from "./barrel.js";',
      'import * as other from "./second.js";',
      'export const data = { info: { initial: Local.Ready, quoted: Local["user mode"], done: other.Mode.Stop } } as const;',
      'export const mutable = { initial: Local.Ready, done: other.Mode.Stop };',
    ].join('\n'),
    'copy.ts': [
      'import { data, mutable } from "./data.js";',
      'enum Mode { Ready = "wrong" }',
      'export const snapshot = { ...data } as const;',
      'export const copy = mutable;',
    ].join('\n'),
    'compatible.ts': [
      'import { Mode as Source } from "./subset.js";',
      'import { Mode as Target } from "./first.js";',
      'export const valid: Target.Ready = Source.Ready;',
    ].join('\n'),
  };
  for (const [file, text] of Object.entries(crossFiles)) writeFileSync(join(cross, file), text);
  const strict = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext'];
  const invoke = (bin, args) => spawnSync(bin, [...strict, ...args], { cwd: cross, encoding: 'utf8' });
  for (const [bin, dir] of [[cli, 'out'], [reference, 'ref']]) {
    if (!bin) continue;
    const built = invoke(bin, ['--declaration', '--emitDeclarationOnly', '--rootDir', '.', '--outDir', dir,
      'copy.ts', 'compatible.ts']);
    assert.equal(built.status, 0, built.stdout + built.stderr);
    const copy = readFileSync(join(cross, dir, 'copy.d.ts'), 'utf8');
    assert.match(copy, /import\("\.\/first\.js"\)\.Mode\.Ready/);
    assert.match(copy, /import\("\.\/second\.js"\)\.Mode\.Stop/);
    assert.doesNotMatch(copy, /declare enum Mode|\bany\b/);
    const data = readFileSync(join(cross, dir, 'data.d.ts'), 'utf8');
    assert.match(data, /Local\.Ready/);
    assert.match(data, /other\.Mode\.Stop/);
    if (!reference) continue;
    writeFileSync(join(cross, 'consume.ts'), [
      'import { Mode as First } from "./' + dir + '/first.js";',
      'import { Mode as Second } from "./' + dir + '/second.js";',
      'import { snapshot, copy } from "./' + dir + '/copy.js";',
      'const first: First.Ready = snapshot.info.initial;',
      'const quoted: (typeof First)["user mode"] = snapshot.info.quoted;',
      'const second: Second.Stop = snapshot.info.done;',
      'copy.initial = First.Stop;',
      '// @ts-expect-error a member from an incompatible enum does not fit',
      'copy.initial = Second.Stop;',
      '// @ts-expect-error a readonly member cannot be assigned',
      'snapshot.info.done = Second.Stop;',
    ].join('\n'));
    const consumer = invoke(reference, ['--noEmit', 'consume.ts']);
    assert.equal(consumer.status, 0, consumer.stdout + consumer.stderr);
    writeFileSync(join(cross, 'incompatible.ts'), [
      'import { Mode as Source } from "./first.js";',
      'import { Mode as Target } from "./subset.js";',
      'const invalid: Target.Ready = Source.Ready;',
    ].join('\n'));
    const invalid = invoke(bin, ['--noEmit', 'incompatible.ts']);
    assert.notEqual(invalid.status, 0);
    assert.match(invalid.stdout + invalid.stderr, /TS2322/);
    assert.doesNotMatch(invalid.stdout + invalid.stderr, /#.*#Mode/);
    writeFileSync(join(cross, 'private.ts'),
      'enum Hidden { Ready = "r" } export const item = { tag: Hidden.Ready } as const;');
    writeFileSync(join(cross, 'leak.ts'),
      'import { item } from "./private.js"; export const copy = { ...item } as const;');
    const leak = invoke(bin, ['--declaration', '--emitDeclarationOnly', '--rootDir', '.', '--outDir', dir, 'leak.ts']);
    assert.notEqual(leak.status, 0);
    assert.match(leak.stdout + leak.stderr, bin === cli ? /TS90004/ : /TS4023/);
    assert.ok(!existsSync(join(cross, dir, 'leak.d.ts')));
  }

  run([
    'type Start = number;',
    'export enum Mode { Idle, Ready = 0xff, Next, Last = 255, }',
    'export enum Direction { Left = "left", Right = "right" }',
    'export enum Mixed { X = "x", Y = -2, Auto, F = +2.5, G, "quoted key" = 1_000 }',
    'export enum Bases { Hex = 0xAb, Octal = 0o57, Binary = 0b110, Scientific = 1e3 }',
    'export enum Empty {}',
    'enum Local { LocalKey = 9 };',
    'export const start: Start = Local.LocalKey;',
    'export const label: string = Mode[Mode.Ready];',
    'export const choice: Direction = Direction.Right;',
  ].join('\n'));
  const ns = await import(pathToFileURL(join(cwd, 'colors.mjs')));
  assert.deepEqual(ns.Mode, { Idle: 0, Ready: 255, Next: 256, Last: 255, 0: 'Idle', 255: 'Last', 256: 'Next' });
  assert.deepEqual(ns.Direction, { Left: 'left', Right: 'right' });
  assert.deepEqual(ns.Mixed, { X: 'x', Y: -2, Auto: -1, F: 2.5, G: 3.5, 'quoted key': 1000,
    '-2': 'Y', '-1': 'Auto', '2.5': 'F', '3.5': 'G', 1000: 'quoted key' });
  assert.deepEqual(ns.Bases, { Hex: 171, Octal: 47, Binary: 6, Scientific: 1000,
    171: 'Hex', 47: 'Octal', 6: 'Binary', 1000: 'Scientific' });
  assert.deepEqual(ns.Empty, {});
  assert.deepEqual([ns.start, ns.Local, ns.label, ns.choice], [9, undefined, 'Last', 'right']);

  run(`
    function before() { return typeof Top; }
    export const initial = before();
    enum Top { A }
    export const seen: object[] = [];
    for (let i = 0; i < 2; i++) {
      enum Token { A }
      seen.push(Token);
    }
    export namespace Catalog {
      export enum Key { A }
      export const original = Key;
      export const marker = {}
      export enum Key { B = 2 }
    }
    export namespace Catalog {
      export enum Key { 'quoted"key' = 3 }
    }
    export namespace Product {
      export namespace Version { export const tag = "v"; }
      export enum Version { Old, Current }
      export enum Stage { Ready = 1 }
      export namespace Stage { export const tag = "s"; }
    }
  `, 0, 'scopes');
  const { initial, seen, Catalog, Product } = await import(pathToFileURL(join(cwd, 'scopes.mjs')));
  assert.equal(initial, 'undefined');
  assert.equal(seen.length, 2);
  assert.notEqual(seen[0], seen[1]);
  assert.equal(Catalog.original, Catalog.Key);
  assert.deepEqual(Catalog.marker, {});
  assert.deepEqual(Catalog.Key, { 0: 'A', 2: 'B', 3: 'quoted"key', A: 0, B: 2, 'quoted"key': 3 });
  assert.deepEqual([Product.Version.tag, Product.Version.Current, Product.Stage.tag, Product.Stage.Ready],
    ['v', 1, 's', 1]);

  // A local enum remains uninitialized until its declaration executes.
  run(`
    export namespace Box {
      function probe() { return typeof Flag; }
      export const early = probe();
      export enum Flag { One }
    }
  `, 0, 'early');
  await assert.rejects(import(pathToFileURL(join(cwd, 'early.mjs'))), ReferenceError);

  const merged = readFileSync(new URL('./differential/enum-merge.ts', import.meta.url), 'utf8');
  run(merged, 0, 'merged');
  const { Bits, original, Label, Registry, choose, local } =
    await import(pathToFileURL(join(cwd, 'merged.mjs')));
  assert.equal(original, Bits);
  assert.deepEqual([Bits.Both, Bits.Shift, Bits.Idle, Bits.Next, Bits[1]], [3, 6, 0, 1, 'Next']);
  assert.equal(Label.Value, 'log:7');
  assert.deepEqual([Registry.privateValue, Registry.Code.Start, Registry.Code.Next, Registry.Code.Last], [51, 4, 5, 6]);
  assert.equal(local(), 11);
  assert.equal(choose(0), 12);
  assert.throws(() => choose(1), ReferenceError);
  if (reference) {
    const flags = ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext', '--pretty', 'false'];
    const compile = spawnSync(reference, [...flags, '--outDir', 'ts7', 'merged.mts'],
      { cwd, encoding: 'utf8', timeout: 10000 });
    assert.ifError(compile.error);
    assert.equal(compile.status, 0, compile.stdout + compile.stderr);
    const baseline = await import(pathToFileURL(join(cwd, 'ts7/merged.mjs')));
    assert.equal(baseline.original, baseline.Bits);
    assert.deepEqual([Bits, Label, Registry], [baseline.Bits, baseline.Label, baseline.Registry]);
    assert.deepEqual([local(), choose(0)], [baseline.local(), baseline.choose(0)]);
    assert.throws(() => baseline.choose(1), ReferenceError);
    const check = spawnSync(reference, [...flags, '--noEmit', 'merged.d.mts'],
      { cwd, encoding: 'utf8', timeout: 10000 });
    assert.ifError(check.error);
    assert.equal(check.status, 0, check.stdout + check.stderr);
  }
  const mergedTypes = readFileSync(join(cwd, 'merged.d.mts'), 'utf8');
  assert.match(mergedTypes, /Both = 3, Shift = 6/);
  assert.match(mergedTypes, /Another = 51/);
  assert.match(mergedTypes, /privateValue = Code\.Another/);

  const constants = readFileSync(new URL('./differential/enum-constants.ts', import.meta.url), 'utf8');
  run(constants, 0, 'constants');
  const { Access, Message } = await import(pathToFileURL(join(cwd, 'constants.mjs')));
  assert.deepEqual([Access.All, Access.WithoutWrite, Access.Alias, Access.Next, Access[5]], [7, 5, 5, 6, 'Alias']);
  assert.deepEqual([Access.Top, Access.Signed, Access.Unsigned, Access.Inverse],
    [-2147483648, -1073741824, 2147483648, 2147483647]);
  assert.deepEqual([Access.Wrapped, Access.Fraction, Access.Mixed, Access.Negative, Access.Divided,
    Access.Power, Access.Tiny], [2, 3, 3, -5, 2, 512, 0.125]);
  assert.deepEqual(Message, {
    Prefix: 'item', Item: 'item3', Alias: 'item3', Label: 'item:3', Escaped: 'line\n"quote"',
  });
  const types = readFileSync(join(cwd, 'constants.d.mts'), 'utf8');
  assert.match(types, /WithoutWrite = 5, Alias = 5, Next = 6/);
  assert.match(types, /Signed = -1073741824, Unsigned = 2147483648/);
  assert.match(types, /Label = "item:3"/);

  run('enum class { A, B }', 1359);
  run('enum MissingBrace { A = 12', 1005);
  run('enum Invalid { A = "yes", Missing }', 1061);
  run('enum Invalid { B, B = 2 }', 2300);
  run('enum Invalid { 42 = 4 }', 2452);
  run('enum Invalid { "12" = 5 }', 2452);
  run('enum Invalid { Missing = }', 1109);
  run('enum Invalid { #private }', 18024);
  run('enum Invalid { A = A }', 2565);
  run('enum Invalid { A = false }', 18033);
  run('enum Invalid { A = Invalid.B, B = 2 }', 2651);
  run('enum Invalid { A = Invalid.Missing }', 2339);
  run('enum Invalid { A = "yes", B = A * 3 }', 2362);
  run('enum Invalid { A = "yes", B = 3 & A }', 2363);
  run('enum Invalid { A = -2 ** 3 }', 17006);
  run('enum Invalid { A = 2 << 32 }', 6807);
  run('enum Invalid { A = "a" + 2, B }', 1061);
  run('enum Invalid { A = 1 + }', 1109);
  // A parameter is a live read. Imports, globals and declarations not
  // yet bound in this scope still need conservative recovery.
  run('enum Invalid { A = missingBit + 1 }', 2304);
  run('function flag(bit: number) { enum Local { A = bit } }', 0, 'parameter');
  run('enum Local { A = bit } const bit = 2;', 90001);
  run('enum First { A = Later } enum Later { B = unknownBit }', 90001);
  run('import { bit } from "./bits"; enum Local { A = bit }', 90001);
  // A diagnostic-only reference must never turn into executable output.
  writeFileSync(join(cwd, 'unresolved.mts'), 'enum Mode { A = absent }');
  const blocked = spawnSync(cli, ['--noCheck', 'unresolved.mts'], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.equal(blocked.status, 2, blocked.stdout + blocked.stderr);
  assert.match(blocked.stdout + blocked.stderr, /TS90001:/);
  assert.ok(!existsSync(join(cwd, 'unresolved.mjs')));
  run('const Infinity = 3; export enum External { A = Infinity, B }', 0, 'shadowed-inf');
  const { External } = await import(pathToFileURL(join(cwd, 'shadowed-inf.mjs')));
  assert.deepEqual([External.A, External.B], [3, 4]);
  run('export enum GlobalNums { Inf = Infinity, NotNum = NaN }', 0, 'global-nums');
  const { GlobalNums } = await import(pathToFileURL(join(cwd, 'global-nums.mjs')));
  assert.equal(GlobalNums.Inf, Infinity);
  assert.ok(Number.isNaN(GlobalNums.NotNum));
  run('export enum Sample { Computed = Math.random() }', 0, 'sample');
  const { Sample } = await import(pathToFileURL(join(cwd, 'sample.mjs')));
  assert.equal(typeof Sample.Computed, 'number');
  assert.equal(Sample[Sample.Computed], 'Computed');
  run('enum Deep { A = ' + '('.repeat(256) + '1' + ')'.repeat(256) + ' }', 90002);
  const copies = Array.from({ length: 24 }, (_, i) => `x${i + 1} = x${i} + x${i}`);
  run('enum Expansion { x0 = "ab", ' + copies.join(', ') + ' }', 90002);
  // A direct import and two different default re-export forms all
  // point at the same erased enum. Ordinary ambient enums remain live.
  const ambient = mkdtempSync(join(cwd, 'const-'));
  const files = {
    'base.d.ts': [
      'export const enum Kind { Read = 4, Write, Red = "red", Negative = -2 }',
      'export enum Runtime { Read = 8 }',
    ],
    'forward.d.ts': ['export { Kind as default } from "./base";'],
    'star.d.ts': ['export * from "./base";'],
    'indirect.d.ts': ['import { Kind as Code } from "./star";', 'export default Code;'],
    'consumer.ts': [
      'import { Kind } from "./base";',
      'import First from "./forward";',
      'import Second from "./indirect";',
      'Kind.Read;', 'First.Write;', 'Second.Red;',
    ],
    'published.ts': [
      'import * as library from "./base";',
      'export { library };',
      'export const use = library.Kind.Negative.toString();',
    ],
    'mixed.ts': [
      'import { Kind as K, Runtime } from "./base";',
      'import * as shared from "./star";',
      'const local = K["Red"];',
      'const joined = shared.Kind.Write + shared.Runtime.Read;',
      'const normal = Runtime.Read;',
      'const negative = K.Negative.toString();',
      'function shadow(K: { Read: string }) { return K.Read; }',
    ],
  };
  for (const [file, lines] of Object.entries(files)) writeFileSync(join(ambient, file), lines.join('\n'));
  const emit = (compiler, dir, options = []) => {
    const result = spawnSync(compiler, [...options, '--moduleDetection', 'legacy', '--rootDir', '.',
      '--module', 'esnext', '--outDir', dir, ...Object.keys(files)], { cwd: ambient, encoding: 'utf8' });
    assert.equal(result.status, 0, result.stdout + result.stderr);
    return ['consumer.js', 'mixed.js', 'published.js'].map(file => readFileSync(join(ambient, dir, file), 'utf8')
      .split(/\r?\n/).map(line => line.trim()).filter(Boolean));
  };
  const generated = emit(cli, 'out');
  assert.deepEqual(generated[0], ['4 /* Kind.Read */;', '5 /* First.Write */;', '"red" /* Second.Red */;', 'export {};']);
  assert.ok(generated[1].includes('import { Runtime } from "./base";'));
  assert.ok(generated[1].includes('const joined = 5 /* shared.Kind.Write */ + shared.Runtime.Read;'));
  assert.ok(generated[1].includes('function shadow(K) { return K.Read; }'));
  assert.ok(generated[2].includes('import * as library from "./base";'));
  assert.ok(generated[2].includes('export const use = (-2 /* library.Kind.Negative */).toString();'));
  if (reference) assert.deepEqual(generated, emit(reference, 'expected', ['--ignoreConfig', '--target', 'esnext']));

  // Implementation files contribute const members to the type and
  // declaration graphs, but do not require a JavaScript enum object.
  const source = mkdtempSync(join(cwd, 'const-source-'));
  const programs = {
    'values.ts': [
      'export const enum Kind { Open = 1, Run = Open << 2, Stop = -1, Red = "red" }',
      'export enum Day { Sun = 7, Mon }',
    ],
    'mixed.ts': ['export { Kind as default, Day } from "./values";'],
    'local.ts': ['import { Kind as K } from "./values";', 'export default K;'],
    'used.ts': [
      'import K, { Day } from "./mixed";',
      'import Alias from "./local";',
      'export const value = K.Run;',
      'export const word = Alias["Red"];',
      'export const regular = Day.Mon;',
      'export const enum Local { Start = K.Run, Stop = Start + 1 }',
      'export const direct = Local.Stop;',
      'export function show(K: { Open: number }) { return K.Open; }',
    ],
    'copy.ts': [
      'import { Day as Imported } from "./values";',
      'enum Day { Start = Imported.Sun, Next }',
    ],
    'scope.ts': [
      'export namespace Codes { export const enum Modes { Low = 1, High = Low * 2 } }',
      'export const sample = Codes.Modes.High;',
      'export namespace Catalog { export declare enum State { Idle, Ready } }',
      'namespace Actions { declare enum Step { First } }',
      'namespace Options { export declare const enum Mode { Normal } }',
      'export function read(): number { const enum F { Tick = 4 } return F.Tick; }',
    ],
    // No const enum in the source. Initializers still need its values
    // through both kinds of re-export, even during unchecked compilation.
    'ordinary.ts': ['export enum Level { Low = 6, High = Low << 2, Title = "T" }'],
    'named.ts': ['export { Level as Grade } from "./ordinary";'],
    'star.ts': ['export * from "./named";'],
    'derived.ts': [
      'import { Grade as G } from "./star";',
      'export enum Result { Value = G.High + 1, Text = G.Title + "A" }',
      'export const stillLive = G.Low;',
    ],
  };
  for (const [file, lines] of Object.entries(programs)) writeFileSync(join(source, file), lines.join('\n'));
  const compile = (compiler, dir, options = []) => {
    const result = spawnSync(compiler, [...options, '--moduleDetection', 'legacy', '--rootDir', '.',
      '--module', 'esnext', ...(options.includes('--noCheck') ? [] : ['-d']), '--outDir', dir, ...Object.keys(programs)], { cwd: source, encoding: 'utf8' });
    assert.equal(result.status, 0, result.stdout + result.stderr);
    return Object.keys(programs).map(file => readFileSync(join(source, dir, file.replace(/\.ts$/, '.js')), 'utf8')
      .replace(/\s+/g, ' ').trim());
  };
  const output = compile(cli, 'out');
  assert.deepEqual(compile(cli, 'unchecked', ['--noCheck']), output);
  assert.equal(output[2], 'export {};');
  assert.match(output[3], /const direct = 5 \/\* Local\.Stop \*\//);
  assert.match(output[3], /function show\(K\) \{ return K\.Open; \}/);
  assert.match(output[4], /Day\["Start"\] = 7/);
  assert.match(output[5], /export var Catalog;/);
  assert.match(output[5], /var Actions;/);
  assert.doesNotMatch(output[5], /var (Codes|Options|State|Step|Mode)\b/);
  assert.match(output[5], /return 4 \/\* F\.Tick \*\//);
  assert.match(output.at(-1), /Result\["Value"\] = 25/);
  assert.match(output.at(-1), /Result\["Text"\] = "TA"/);
  assert.match(output.at(-1), /stillLive = G\.Low/);
  assert.match(readFileSync(join(source, 'out', 'values.d.ts'), 'utf8'), /export declare const enum Kind/);
  if (reference) {
    assert.deepEqual(output, compile(reference, 'expected', ['--ignoreConfig', '--target', 'esnext']));
    const verify = spawnSync(reference, ['--ignoreConfig', '--strict', '--module', 'esnext', '--noEmit',
      ...Object.keys(programs).map(name => join('out', name.replace(/\.ts$/, '.d.ts')))], { cwd: source, encoding: 'utf8' });
    assert.equal(verify.status, 0, verify.stdout + verify.stderr);
  }
  // String substitutions are synthesized as JavaScript source. Preserve
  // UTF-16 surrogate pairs and keep a following digit outside a NUL escape.
  const text = String.raw`const enum Text {
    Letter = "É😀ß", Currency = "\€", Newline = "1π" + "y\u2029",
    Control = "\t\v\b\r\n\f\x7f\x1C\0\x01", Digit = "\x001"
  }
  export const escaped = [Text.Letter, Text.Currency, Text.Newline, Text.Control, Text.Digit];`;
  writeFileSync(join(cwd, 'escaped.mts'), text);
  function substituted(bin, dir) {
    const result = spawnSync(bin, ['--ignoreConfig', '--module', 'esnext', '--target', 'esnext',
      '--outDir', dir, 'escaped.mts'], { cwd, encoding: 'utf8' });
    assert.ifError(result.error);
    assert.equal(result.status, 0, result.stdout + result.stderr);
    return readFileSync(join(cwd, dir, 'escaped.mjs'), 'utf8');
  }
  const escaped = substituted(cli, 'strings');
  assert.ok(escaped.includes(String.raw`"\u00C9\uD83D\uDE00\u00DF"`));
  assert.ok(escaped.includes(String.raw`"\x001"`));
  if (reference) assert.equal(escaped.trim(), substituted(reference, 'strings-ref').trim());
  const runtime = await import(pathToFileURL(join(cwd, 'strings', 'escaped.mjs')));
  assert.deepEqual(runtime.escaped, ['É😀ß', '€', '1πy\u2029', '\t\v\b\r\n\f\x7f\x1C\0\x01', '\x001']);

  run('const enum Bad { A = Math.random() }', 2474);
  run('const enum Bad { A } const ref = Bad;', 2475);
  run('const enum Bad { A } const ref = Bad[0];', 2476);
  run('const enum Bad { A = 1 / 0 }', 2477);
  run('const enum Bad { A = 0 / 0 }', 2478);
  run('const enum Bad { A } enum Bad { B = 2 }', 2567);
  run('const enum Bad { A } const ref = Bad["Missing"];', 2339);

  console.log('Enum forward and reverse mappings, constant expressions, declarations and diagnostics passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
