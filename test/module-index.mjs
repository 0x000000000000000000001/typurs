import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-module-index-'));
const put = (name, body) => writeFileSync(join(cwd, name), body);
function run(bin, args, expected = []) {
  const cmd = ['--ignoreConfig', '--module', 'esnext', '--pretty', 'false', ...args];
  const proc = spawnSync(bin, cmd, { cwd, encoding: 'utf8', timeout: 15000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  const diagnostics = [...output.matchAll(/\(\d+,\d+\): error TS(\d+):/g)];
  assert.deepEqual(diagnostics.map(m => Number(m[1])), expected, output);
  assert.equal(proc.status === 0, !expected.length, output);
  return diagnostics.map(m => m[0]);
}
function check(file, codes = []) {
  const args = ['--noEmit', file];
  const positions = run(cli, args, codes);
  if (reference) assert.deepEqual(positions, run(reference, args, codes), file);
}

try {
  // Exercise sparse and dense lookups. The input, public and imported names
  // have different orders. Several names are both a type and a value.
  for (const width of [2, 127]) {
    const ids = Array.from({ length: width }, (_, i) => 'x' + i);
    put('local.mts', [
      ...ids.map((id, i) => 'const ' + id + ' = ' + (i + 1) + ';'),
      'type Dual = { n: number };',
      'const Dual = 42;',
      'class Pair { n: number = 2; }',
      'function pick(d: Dual):number { return d.n; }',
      'export { ' + ids.join(', ') + ', Dual, Pair, pick };',
    ].join('\n'));
    const aliases = ids.map(id => id + ' as public' + id).reverse();
    put('api.mts', 'export { ' + aliases.join(', ') + ', Dual as Shared, Pair, pick as choose } from "./local.mjs";');
    const imports = ids.map(id => 'public' + id + ' as ' + id);
    const use = [
      'import { ' + imports.join(', ') + ', Shared, Pair, type choose } from "./api.mjs";',
      'const obj:Shared = { n: Shared };',
      'const p:Pair = new Pair();',
      'const n:ReturnType<typeof choose> = p.n;',
      'export const total = obj.n + x0 + x' + (width - 1) + ';',
    ].join('\n');
    put('use.mts', use);
    check('use.mts');
    const out = 'output' + width;
    run(cli, ['--outDir', out, 'use.mts']);
    const js = join(cwd, out, 'use.mjs');
    assert.doesNotMatch(readFileSync(js, 'utf8'), /choose/);
    assert.equal((await import(pathToFileURL(js))).total, 43 + width);
    put('use.mts', use + '\nconst a:string = Shared;\nconst b:Shared = {n:"oops"};\nchoose(obj);');
    check('use.mts', [2322, 2322, 1361]);
    put('use.mts', use + '\nexport { missingA, missingB };');
    check('use.mts', [2304, 2304]);
  }
  // Distinct modules reuse every short name. The leaf can only be
  // resolved through each intervening module's private alias.
  for (const [depth, width] of [[2, 1], [29, 24]]) {
    const keys = Array.from({length: width}, (_, i) => 'T' + i);
    for (let i = 0; i < depth; ++i) {
      const imports = keys.map(k => k + ' as Prev' + k).join(', ');
      const edge = i ? 'import type {' + imports + '} from "./level' + (i - 1) + '.mjs";\n' : '';
      const types = keys.map((k, j) => 'export interface ' + k + ' { value: ' +
        ((i + j) % 2 ? 'number' : 'string') + '; ' + (i ? 'item: Prev' + k : '') + ' }');
      put('level' + i + '.d.mts', edge + types.join('\n'));
    }
    const last = keys.at(-1);
    const head = 'import type {' + last + ' as Root} from "./level' + (depth - 1) + '.mjs";\n' +
      'interface ' + last + ' { value: boolean }\ndeclare const obj: Root;\n';
    const path = 'obj' + '.item'.repeat(depth - 1) + '.value';
    const leaf = width % 2 ? 'string' : 'number';
    put('use.mts', head + 'const witness: ' + leaf + ' = ' + path + ';');
    check('use.mts');
    put('use.mts', head + 'const bad: boolean = ' + path + ';');
    check('use.mts', [2322]);
  }
  console.log('Module lookup order, aliases and type/value namespaces passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
