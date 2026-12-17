import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const options = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleResolution', 'bundler', '--target', 'esnext', '--moduleDetection', 'legacy'];

function check(files, codes) {
  const cwd = mkdtempSync(join(tmpdir(), 'typurs-script-expando-'));
  try {
    for (const [file, text] of Object.entries(files)) writeFileSync(join(cwd, file), text);
    function run(bin, roots, expected) {
      const p = spawnSync(bin, [...options, '--noEmit', ...roots],
        { cwd, encoding: 'utf8', timeout: 15000 });
      assert.ifError(p.error);
      assert.equal(p.signal, null);
      const output = p.stdout + p.stderr;
      const diagnostics = [...output.matchAll(/^(.+?)\((\d+),(\d+)\): error TS(\d+):/gm)]
        .map(([, file, line, col, code]) => [basename(file), Number(line), Number(col), Number(code)])
        .sort();
      assert.deepEqual(diagnostics.map(d => d[3]).sort(), [...expected].sort(), JSON.stringify(files) + '\n' + output);
      assert.equal(p.status, expected.length ? 2 : 0, output);
      return diagnostics;
    }
    const roots = Object.keys(files);
    for (const order of [roots, [...roots].reverse()]) {
      const diagnostics = run(cli, order, codes);
      if (reference) assert.deepEqual(diagnostics, run(reference, order, codes));
    }

  } finally {
    rmSync(cwd, { force: true, recursive: true });
  }
}

check({
  'function.ts': `function work(x: number) { return x; }
work.own = 3;
work.count = false;
work.done = "bad";
const n: number = work.remote;
const s: string = work.own;
work("bad");`,
  'fields.ts': `namespace work {
  export let count = 1;
  export var done = false;
}
namespace work { export let remote = "str"; }`,
}, [2322, 2322, 2322, 2322, 2345, 2433, 2433]);

check({
  'main.ts': `create.early = 1;
function create(value: string) { return value; }
const early: number = create.early;
create.valid = true;
create.convert = (n: number) => String(n);
const message: string = create(create.convert(create.limit));`,
  'defs.ts': 'declare namespace create { let limit: number; let valid: boolean; }',
}, []);

check({
  'local.ts': `export function separate() { return 1; }
separate.token = "local";
const valid: string = separate.token;`,
  'globals.ts': 'namespace separate { export let token = 2; }',
}, []);

console.log('Script function properties and namespace reopenings verified');
