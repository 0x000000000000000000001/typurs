import assert from 'node:assert/strict';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-declaration-this-'));
const flags = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--target', 'esnext', '--skipLibCheck'];
let next = 0;
function probe(source, options, codes, status, js, dts) {
  writeFileSync(join(cwd, 'case.ts'), source);
  function run(path) {
    const dir = 'emit-' + next++;
    const args = [...flags, ...options, '--outDir', dir];
    const result = check({ path, args }, cwd, 'case.ts').result;
    assert.equal(result.status, status, JSON.stringify(result));
    assert.deepEqual(result.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
    assert.equal(existsSync(join(cwd, dir, 'case.js')), js);
    assert.equal(existsSync(join(cwd, dir, 'case.d.ts')), dts);
    if (dts) {
      const printed = readFileSync(join(cwd, dir, 'case.d.ts'), 'utf8');
      assert.match(printed, /direct\(\): this;/);
      assert.match(printed, /self: this;/);
      assert.match(printed, /list\(\): \(?this\)?\[\];/);
      assert.doesNotMatch(printed, /Hidden/);
      assert.match(printed, /otherInstance: Value;/);
    }
    return result;
  }
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference));
}

const invalid = `export class Box<T> {
  view() { return { self: this }; }
  protected stored = { outer: { data: [this] } };
  get live() { return { current: this }; }
  capture = () => ({ value: this });
  mapped() { const target = this; return [{ read: () => target }]; }
}`;
const valid = `
class Hidden { bad(){ return { hidden: this }; } }
export class Value {
  self = this;
  direct(){ return this; }
  list(){ return [this]; }
  private hidden = { receiver: this };
  explicit(): { item: Value } { return { item: this }; }
  annotated: { item: Value } = { item: this };
  asserted(){ return { item: this as Value }; }
  other(){ return { item: new Value() }; }
  otherSelf(){ return { item: new Value().self }; }
}
export class User { otherInstance = new Value().self; }`;
try {
  const issues = Array(5).fill(2527);
  probe(invalid, ['--noEmit'], [], 0, false, false);
  probe(invalid, ['--declaration', '--noEmit'], issues, 2, false, false);
  probe(invalid, ['--declaration'], issues, 1, true, false);
  probe(invalid, ['--declaration', '--noCheck'], issues, 1, true, false);
  probe(invalid, ['--declaration', '--noEmitOnError'], issues, 1, false, false);
  probe(invalid, ['--declaration', '--emitDeclarationOnly', '--noEmitOnError'], issues, 1, false, false);
  probe(invalid + '\nconst broken: string = 7;', ['--declaration', '--noEmitOnError'], [2322], 1, false, false);
  probe(valid, ['--declaration', '--noEmitOnError'], [], 0, true, true);
  probe(valid, ['--declaration', '--emitDeclarationOnly'], [], 0, false, true);
  console.log('Declaration visibility, polymorphic receivers and skipped outputs passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
