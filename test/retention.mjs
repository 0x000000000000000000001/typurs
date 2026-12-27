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
  // A constructor specialized over a readonly tuple can keep the
  // enclosing symbol table alive if its entry classifier forms a cycle.
  collections: i => `const map${i} = new Map([["key", { n: ${i} }] as const]);
    const set${i} = new Set([map${i}.get("key")]);`,
  loops: i => `function process${i}(input: string | number) {
    let x: string | number = 1;
    while (true) {
      const current: string | number = input;
      x = current;
      if (x === 3) break;
    }
  }`,
};
function median(source, metric, extraEnv = {}) {
  writeFileSync(join(cwd, 'input.ts'), source);
  const samples = [];
  for (let run = 0; run < 3; ++run) {
    const result = spawnSync(cli, ['--noEmit', 'input.ts'], {
      env: {...process.env, MIMALLOC_SHOW_STATS: '1', TYPURS_JOBS: '1', ...extraEnv}, cwd, encoding: 'utf8', timeout: 30000,
    });
    assert.ifError(result.error);
    assert.equal(result.status, 0, result.stdout + result.stderr);
    assert.equal(result.stdout, '');
    samples.push(metric(result.stderr));
  }
  return samples.sort((a, b) => a - b)[1];
}
function remaining(render, count) {
  // Disable process-lifetime phase-arena slab pinning so mimalloc page counts
  // at exit reflect true Perceus reference-count drops.
  return median(Array.from({ length: count }, (_, i) => render(i)).join('\n'), stats => {
    const line = stats.match(/^\s*pages\s*:\s*([0-9.]+\s*[KM]?\s+){2}([0-9.]+)\s*([KM]?)\s*$/m);
    assert.ok(line, 'Expected mimalloc page statistics with peak, total and current counts');
    return Number(line[2]) * ({ '': 1, K: 1024, M: 1048576 })[line[3]];
  }, { PURUST_PHASE_ARENA: '0' });
}

// Copying the prefix at every field can release all pages on exit
// while using quadratic space during parsing. Sample the high-water mark.
function peak(count, paired) {
  const members = Array.from({ length: count }, (_, i) => {
    if (paired && i % 128 === 0) return `get ["x${i}"](): number; set ["x${i}"](n: number);`;
    return i % 2 ? `readonly x${i}?: number;` : `x${i}: number;`;
  });
  return median(`interface Wide {
    ${members.join('\n')}
  }
  declare const view: Wide;
  const first: number = view.x0;
  const last: number = view.x${count - 1};`, stats => {
    const line = stats.match(/peak rss:\s*([0-9.]+)\s*([KMG]?)i?B/);
    assert.ok(line, 'Expected mimalloc peak resident memory');
    const mib = Number(line[1]) * ({ '': 1 / 1048576, K: 1 / 1024, M: 1, G: 1024 })[line[2]];
    assert.ok(mib > 0);
    return mib;
  });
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
  for (const paired of [false, true]) {
    const label = paired ? 'fields and accessors' : 'fields';
    const small = peak(1201, paired);
    const large = peak(7201, paired);
    console.log(`${label} · median peak MiB for 1201 and 7201 keys · ${small} and ${large}`);
    // Six times the width, with headroom for allocator size classes.
    assert.ok(large <= small * 9, `${label} grew too quickly. Check for copies of the member array.`);
  }
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
