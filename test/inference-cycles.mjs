import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const options = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleResolution', 'bundler', '--target', 'esnext', '--moduleDetection', 'legacy', '--noEmit'];

function check(files, codes) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-inference-cycles-'));
  try {
    for (const [file, text] of Object.entries(files)) writeFileSync(join(cwd, file), text);
    const run = bin => {
      const p = spawnSync(bin, [...options, ...Object.keys(files)], { cwd, encoding: 'utf8', timeout: 10000 });
      assert.ifError(p.error);
      const output = p.stdout + p.stderr;
      assert.equal(p.status, codes.length ? 2 : 0, output);
      const diagnostics = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
        .map(([, file, line, col, code]) => [basename(file), Number(line), Number(col), Number(code)]);
      assert.deepEqual(diagnostics.map(d => d[3]).sort(), codes.slice().sort(), output);
      return diagnostics.sort();
    };
    const found = run(cli);
    if (reference) assert.deepEqual(found, run(reference));
  } finally {
    rmSync(cwd, { force: true, recursive: true });
  }
}

check({
  'jobs.ts': `export class Jobs {
  run() {
    this.stop().then(value => { const count: number = value; });
    this.idle().then(value => { const done: void = value; });
    this.wait().then(value => { const text: string = value; });
    this.explicit().then(value => value.toUpperCase());
    const bad: Promise<string> = this.stop();
    const wrong: number = this.sync();
  }
  async stop() { if (Math.random()) return; }
  async idle() {}
  async wait() {
    await this.idle();
    const nested = () => { return 1; };
    return;
  }
  async explicit(): Promise<string> { return "ready"; }
  sync() { return; }
}`,
  'use.ts': `import { Jobs } from "./jobs";
new Jobs().stop().then(value => value.missing);`
}, [2322, 2322, 2322, 2322, 2339]);

check({
  'queries.ts': `export {};
const deferred: typeof deferred = () => 1;
let first: typeof second;
let second: typeof first;
type Snapshot = typeof state;
let state: Snapshot[];
function self(value: typeof value) {}
function render(input: string) {
  const worker = (): (() => input) => {};
  type ErrorType = input;
  const missing: UnknownType = "x";
}`
}, [2502, 2502, 2502, 2456, 2502, 2502, 2355, 2749, 2749, 2304]);

check({
  'valid.ts': `export {};
let node: { next: typeof node };
let producer: () => typeof producer;
var old: number;
var old: typeof old;
interface Box<T> { value: T }
type Rec = Box<typeof boxed>;
declare const boxed: Rec;
type Items = (typeof items)[];
declare const items: Items;
function render(input: string) {
  type input = number;
  const worker = (): input => 1;
  return worker();
}`
}, []);

check({
  'effects.ts': `export {};
function publish(input: string, callback: any) {
  type Reader = (item: unknown) => item is Snapshot;
  const read: Reader = callback;
  read(input);
  type Snapshot = typeof input;
}
function consume(input: number, callback: any) {
  const read: () => Snapshot = callback;
  read();
  type Snapshot = typeof input;
}
function delayed(input: number, callback: any) {
  const read: () => Snapshot = callback;
  const result = read();
  type Snapshot = typeof input;
  return result;
}
function argument(input: number, callback: any) {
  const write: (n: Snapshot) => void = callback;
  write(1);
  type Snapshot = typeof input;
}
function prior(input: number, callback: any) {
  type Snapshot = typeof input;
  const read: () => Snapshot = callback;
  read();
}`
}, [2456, 2456]);

check({
  'z-first.ts': `function duplicate() {}
const parse: (n: number) => string = n => String(n);`,
  'a-second.ts': `function duplicate() {}
parse("wrong");
const parse: (s: string) => number = s => s.length;
const text: string = parse(1);`,
  'independent.ts': `export {};
const parse = (s: string) => s.length;
const count: number = parse("local");
function duplicate() {}`
}, [2393, 2393, 2451, 2451, 2345]);

check({
  'first.ts': `declare function read(text: string): string;`,
  'second.ts': `declare function read(value: number): number;`,
  'consumer.ts': `const s: string = read("s");
const n: number = read(3);`
}, []);
