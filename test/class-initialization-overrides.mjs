import assert from 'node:assert/strict';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-class-initialization-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'force'];
const read = file => readFileSync(join(cwd, file), 'utf8');

function verify(source, codes = [], emit = false) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = (path, dir) => {
    const args = emit ? ['--declaration', '--emitDeclarationOnly', '--outDir', dir] : ['--noEmit'];
    return check({ path, args: [...flags, ...args] }, cwd, 'use.ts').result;
  };
  const actual = run(cli, 'out');
  if (reference) assert.deepEqual(actual, run(reference, 'ref'), source);
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
  assert.equal(actual.status === 0, codes.length === 0, source);
  if (emit) {
    const declaration = read('out/use.d.ts');
    if (reference) assert.equal(declaration.trim(), read('ref/use.d.ts').trim());
    return declaration;
  }
}

try {
  const valid = verify(`export class Stats {
  static accessor total: number = 1;
  static { this.total = 2; }
  static last = this.total;
  static set seen(value: number) {}
  static { this.seen = 3; }
}`, [], true);
  assert.match(valid, /static accessor total: number;/);
  assert.match(valid, /static last: number;/);

  // A later field definition can overwrite an eager assignment.
  // The body of a method is checked separately from its declaration.
  const early = verify(`export class Early {
  static { this.first = 1; }
  static first: number;
  static { Early.second = 1; }
  static accessor second = 2;
  static third: number = this.fourth;
  static get fourth() { return 1; }
  value: number = (this.next = 2);
  next = 1;
}`, [2729, 2729, 2729, 2729], true);
  assert.match(early, /static accessor second: number;/);
  verify(`class Deferred {
  static { this.optional = 1; this.run(); }
  static optional?: number;
  static run() { this.later = 1; }
  static later: number;
  constructor() { this.id = 1; }
  id: number;
  result = this.current;
  get current() { return 1; }
}`);
  verify(`class Inferred {
  static { this.result = 1; }
  static accessor result;
}`, [2729]);

  const mixins = `function readable<T extends { new (...args: any[]): {} }>(base: T) {
  return class extends base { get value() { return ""; } };
}
class Read { get value() { return ""; } }
class Write { set value(n: string) {} }
class Both { get value() { return ""; } set value(n: string) {} }`;
  // Different getter/setter combinations merge into an ordinary property.
  verify(`${mixins}
class Valid extends readable(Read) { get value() { return "ok"; } }
class ValidField extends readable(Write) { value = "ok"; }`);
  verify(`${mixins}
class Invalid extends readable(Write) { get value() { return "no"; } }
class InvalidAuto extends readable(Both) { accessor value = ""; }
class InvalidField extends readable(Read) { value = ""; }`, [2611, 2611, 2610], true);
  verify(`${mixins}
class Paired extends readable(Write) {
  get value() { return ""; }
  set value(n: string) {}
}
class Reverse extends readable(Both) {
  set value(n: string) {}
  get value() { return ""; }
}
class Method extends readable(Write) { value() { return ""; } }
class MissingInitializer extends readable(Write) { value!: string; }`, [2611, 2611, 2416, 2425, 2612]);
  console.log('Checked class initialization order, mixin accessor overrides and declaration emit');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
