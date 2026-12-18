import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-merged-arguments-'));
const put = (file, source) => writeFileSync(join(cwd, file), source + '\n');

function check(source, expected, declaration = 'api.d.ts') {
  put('use.ts', source);
  function run(bin) {
    const p = spawnSync(bin, ['--ignoreConfig', '--noEmit', '--pretty', 'false', '--strict',
      '--moduleDetection', 'legacy', '--module', 'esnext', '--moduleResolution', 'bundler',
      '--target', 'esnext', '--skipLibCheck', declaration, 'use.ts'],
    { cwd, encoding: 'utf8', timeout: 15000 });
    assert.ifError(p.error);
    assert.equal(p.signal, null);
    const text = p.stdout + p.stderr;
    const diagnostics = [...text.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
      .map(([, file, line, col, code]) => [resolve(cwd, file), Number(line), Number(col), Number(code)]);
    assert.deepEqual(diagnostics.map(d => d[3]).sort(), [...expected].sort(), source + '\n' + text);
    assert.equal(p.status, expected.length ? 2 : 0, text);
    return diagnostics.sort();
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
}

try {
  const members = `namespace build {
  interface Chain { chain(): this; value: number }
  interface Plain { reset(): Plain; value: number }
  interface Fluent extends Chain { label: string }
  interface Client extends Chain {
    Chain: new () => Chain;
    Plain: new () => Plain;
    Fluent: new () => Fluent;
    title: string;
    stringify(): string;
  }
}`;
  put('api.d.ts', `declare module "client" {
  ${members}
  const build: build.Client;
  export = build;
}`);
  put('local.d.ts', `declare ${members}
declare const build: build.Client;
export = build;`);
  put('relay.d.ts', 'import build = require("./local"); export = build;');
  for (const [path, file] of [['client', 'api.d.ts'], ['./local', 'local.d.ts'], ['./relay', 'relay.d.ts']]) {
    const imports = `import root, * as lib from "${path}";
import { Chain, Plain, Fluent, chain, stringify } from "${path}";
import type { Chain as TypeChain } from "${path}";
declare const value: Chain;
declare function consume(input: Chain): void;
`;
    check(imports + `const title: string = lib.chain().title;
const self: lib.Client = chain();
const original: lib.Chain = new Chain();
const reset: Plain = new lib.Plain().reset();
const inherited: Fluent = new Fluent().chain();
const text: string = stringify();
const n: number = value.chain().value;
const same: TypeChain = value;
consume(value.chain());`, [], file);

    // A named import combines the static property and the interface.
    // The qualified interface still has its original receiver identity.
    check(imports + `const a: Chain = lib.chain();
const b: TypeChain = root.chain();
const c: Chain = new Chain();
consume(new lib.Chain());
const wrong: string = value.chain().value;
const unavailable: number = stringify();`, [2322, 2322, 2322, 2345, 2322, 2322], file);
  }

  // Re-exporting only the merged name must retain its receiver even
  // when the consumer has no direct import of the original namespace.
  put('bridge.ts', 'export { Chain as Action, chain as launch } from "./local";');
  check(`import { Action, launch } from "./bridge";
declare const item: Action;
const ok: number = item.chain().value;
const same: Action = item.chain();
const wrong: Action = new Action();
const other: Action = launch();
const invalid: string = item.chain().value;`, [2322, 2322, 2322], 'bridge.ts');

  // The merged interface has its own generic receiver. Instantiating the
  // imported alias leaves this original parameter in method results.
  put('api.d.ts', `declare module "typed" {
  namespace api {
    interface Reader<T> { read(): this; value: T }
    interface Service extends Reader<string> { Reader: new<T>() => Reader<T> }
  }
  const api: api.Service;
  export = api;
}`);
  check(`import * as ns from "typed";
import { Reader } from "typed";
declare const item: Reader<string>;
const original: string = item.value;
const aliased: Reader<string> = item;
const created: string = new Reader<string>().value;
const service: Reader<string> = ns.read();
const fromInstance: Reader<string> = item.read();
const wrong: string = item.read().value;`, [2322, 2322, 2322]);

  // A method returning its concrete receiver should round-trip through
  // declaration emit without exposing a private qualified name.
  put('public.ts', `import * as lib from "./local";
import { Chain, chain } from "./local";
declare const input: Chain;
export const result = input.chain().value;
export const created = new Chain();
export const inherited = lib.chain();
export const named = chain();`);
  function emit(bin, dir) {
    const p = spawnSync(bin, ['--ignoreConfig', '--strict', '--module', 'esnext', '--target', 'esnext',
      '--moduleResolution', 'bundler', '--declaration', '--emitDeclarationOnly', '--rootDir', '.',
      '--outDir', dir, 'public.ts'], { cwd, encoding: 'utf8', timeout: 15000 });
    assert.ifError(p.error);
    assert.equal(p.status, 0, p.stdout + p.stderr);
    return readFileSync(join(cwd, dir, 'public.d.ts'), 'utf8').trim();
  }
  const actual = emit(cli, 'out');
  assert.match(actual, /result: number;/);
  assert.match(actual, /created: lib\.Chain;/);
  assert.match(actual, /inherited: lib\.Client;/);
  assert.match(actual, /named: lib\.Client;/);
  if (reference) assert.equal(actual, emit(reference, 'reference'));

  put('api.d.ts', `declare module "config" {
  interface Shared<T> { readonly version: T; note?: string }
  interface Fast extends Shared<number> { mode: "fast"; timeout: number }
  interface Slow extends Shared<number> { mode: "slow"; retries: number }
  type Options = Fast | Slow;
  const options: Options;
  export = options;
}`);
  check(`import * as config from "config";
import { version, note, mode, timeout, retries, toString } from "config";
const n: number = config.version;
const key: "fast" | "slow" = mode;
const optional: string | undefined = note;
const wrong: boolean = version;
const required: string = config.note;`, [2305, 2305, 2305, 2322, 2322]);

  put('api.d.ts', `declare module "parser" {
  interface Handler { parse(input: string): number; title: string }
  interface Plugin extends Handler { (input: string): number; readonly kind: "plugin" }
  const plugin: Plugin;
  export = plugin;
}`);
  check(`import plugin, * as lib from "parser";
import { parse, title, kind } from "parser";
const first: number = plugin("1");
const second: number = lib.default("1");
const third: number = parse("");
const fourth: string = lib.parse("");
const wrong: number = title;
const other: "other" = kind;
lib("1");`, [2322, 2322, 2322, 2349]);

  console.log('Merged type and value imports, inherited members and receiver types passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
