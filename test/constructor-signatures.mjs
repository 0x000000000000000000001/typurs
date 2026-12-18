import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-ctor-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force'];
const put = (name, source) => writeFileSync(join(cwd, name), source);

function verify(path, file, flags = ['--noEmit'], codes = []) {
  const actual = check({ path, args: [...args, ...flags] }, cwd, file).result;
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), JSON.stringify(actual));
  return actual;
}

async function emit(path, dir) {
  verify(path, 'values.mts', ['--declaration', '--noEmitOnError', '--outDir', dir]);
  const text = readFileSync(join(cwd, dir, 'values.d.mts'), 'utf8');
  assert.match(text, /label: string;/);
  assert.match(text, /constructor\(\);/);
  assert.match(text, /value: T;/);
  assert.doesNotMatch(text, /\bany\b/);
  const api = await import(pathToFileURL(join(cwd, dir, 'values.mjs')));
  assert.equal(new api.Report().label, 'draft');
  assert.equal(new api.RecordPair(undefined, 'a').index, 1);
  assert.equal(new api.Mixed().optional, undefined);
  assert.equal(new api.Mixed().nullable, undefined);
  assert.equal(new api.Mixed().copied, 'log');
  assert.equal(new api.Mixed('blue').length, 4);
  assert.equal(new api.Wrapped('wrapped').value, 'wrapped');
  assert.equal(new api.Split().title, 'demo');
  assert.equal(new api.Split({title: 'test'}, [11, 12]).first, 11);
  assert.equal(new api.Property().field, 2);
}

try {
  put('values.mts', `export class Report {
  label;
  constructor();
  constructor(text = "draft") { this.label = text; }
}
export class RecordPair {
  index;
  suffix;
  constructor(index = 1, suffix: string) { this.index = index; this.suffix = suffix; }
}
export class Mixed {
  present;
  nullable;
  optional;
  length;
  copied;
  constructor(text: string | undefined = "log", item: string | undefined = undefined, size = text.length, flag?: boolean) {
    this.present = text;
    this.nullable = item;
    this.optional = flag;
    this.length = size;
    const alias = text;
    this.copied = alias;
  }
}
export class Wrapped<T> {
  value;
  constructor(seed: T, value = seed) { this.value = value; }
}
export class Split {
  title;
  first;
  constructor({title} = {title: "demo"}, [first] = [3, 5]) {
    this.title = title; this.first = first;
  }
}
export class Property {
  field;
  constructor(public index = 2, public last = index) { this.field = last; }
}`);
  put('client.mts', `import { Report, RecordPair, Mixed, Wrapped, Split, Property } from "./values.mjs";
const title: string = new Report().label;
const early: number = new RecordPair(undefined, "a").index;
const text: string = new Mixed(undefined).present;
const length: number = new Mixed("abc").length;
const flag: boolean | undefined = new Mixed().optional;
const wrapped: number = new Wrapped(1).value;
const first: number = new Split().first;
const result: number = new Property(undefined, 3).field;`);
  put('bad.mts', `import { Report, RecordPair, Mixed } from "./values.mjs";
new Report("hidden");
new RecordPair();
const bad1: string = new Mixed().nullable;
const bad2: boolean = new Mixed().optional;`);
  const codes = [2554,2554,2322,2322];
  verify(cli, 'client.mts');
  const actual = verify(cli, 'bad.mts', ['--noEmit'], codes);
  await emit(cli, 'actual');
  if (reference) {
    verify(reference, 'client.mts');
    assert.deepEqual(actual, verify(reference, 'bad.mts', ['--noEmit'], codes));
    await emit(reference, 'expected');
    // Check both directions. An overly broad field can accept every
    // concrete call but still break a consumer reading the result.
    put('pair.mts', `import * as actual from "./actual/values.mjs";
import * as expected from "./expected/values.mjs";
const lhs: typeof expected = actual;
const rhs: typeof actual = expected;`);
    verify(reference, 'pair.mts');
  }
  console.log('Constructor inputs, local defaults, inferred fields and declaration consumers passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
