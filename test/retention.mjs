// Optional diagnostic for purust builds linked with mimalloc. Use successful
// checks only. The CLI can exit before releasing the AST after an error.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const cwd = mkdtempSync(join(tmpdir(), 'typurs-retention-'));
const cases = {
  receivers: i => `interface Fluent${i}<T> { value: T; clone(): this }
    interface Row${i} extends Fluent${i}<number> { name: string }
    type Item${i} = Row${i} & { tag: true };
    declare const data${i}: Item${i};
    const payload${i}: { value: number } = data${i};
    const copy${i}: { clone(): Item${i} } = data${i};`,
  projections: i => `type Row${i} = { [K in "value" | "other"]: { payload: number } };
    declare const data${i}: Row${i};
    const value${i}: number = data${i}.value.payload;
    const other${i}: number = data${i}.other.payload;`,
  classes: i => `declare class Model${i} { name: string; get(): string; }`,
  unions: i => `const value${i}: string | number = ${i};`,
  loops: i => `function process${i}(input: string | number) {
    let x: string | number = 1;
    while (true) {
      const current: string | number = input;
      x = current;
      if (x === 3) break;
    }
  }`,
};
function remaining(render, count) {
  writeFileSync(join(cwd, 'input.ts'), Array.from({length: count}, (_, i) => render(i)).join('\n'));
  const samples = [];
  for (let run = 0; run < 3; ++run) {
    const result = spawnSync(cli, ['--noEmit', 'input.ts'], {
      env: {...process.env, MIMALLOC_SHOW_STATS: '1', TYPURS_JOBS: '1'}, cwd, encoding: 'utf8', timeout: 30000,
    });
    assert.ifError(result.error);
    assert.equal(result.status, 0, result.stdout + result.stderr);
    assert.equal(result.stdout, '');
    const line = result.stderr.match(/^\s*pages\s*:\s*([0-9.]+\s*[KM]?\s+){2}([0-9.]+)\s*([KM]?)\s*$/m);
    assert.ok(line, 'Expected mimalloc page statistics with peak, total and current counts');
    samples.push(Number(line[2]) * ({ '': 1, K: 1024, M: 1048576 })[line[3]]);
  }
  return samples.sort((a, b) => a - b)[1];
}
try {
  const growing = [];
  for (const [label, render] of Object.entries(cases)) {
    const small = remaining(render, 32);
    const large = remaining(render, 1024);
    console.log(`${label} · median pages at exit for 32 and 1024 declarations · ${small} and ${large}`);
    if (large > small) growing.push(label);
  }
  assert.deepEqual(growing, [], 'Larger input left more live pages. Inspect generated recursive closures.');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
