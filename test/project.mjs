// Exercise the native CLI with projects separate from the caller's cwd.
import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const base = mkdtempSync(join(tmpdir(), 'typurs-project-'));
const project = join(base, 'nested project');
const path = name => join(project, name);
function write(name, body) {
  mkdirSync(dirname(path(name)), { recursive: true });
  writeFileSync(path(name), body);
}
function run(args, cwd = base, error = null) {
  const proc = spawnSync(cli, args, { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  if (error) {
    assert.notEqual(proc.status, 0, args.join(' '));
    assert.match(output, error);
  } else {
    assert.equal(proc.status, 0, output);
    assert.equal(output, '');
  }
}
try {
  write('src/alpha.ts', 'export const alpha: number = 1;');
  write('src/deep/b.ts', 'export const beta: boolean = true;');
  write('src/deep/unused.test.ts', 'const invalid = ;');
  write('src/ignored/b.ts', 'const invalid = ;');
  write('src/node_modules/dep/b.ts', 'const invalid = ;');
  write('src/.hidden/b.ts', 'const invalid = ;');
  write('src/build/b.ts', 'const invalid = ;');
  write('src/special.mts', 'export const name: string = "hello";');
  write('tsconfig.json', String.raw`{
    // Relative to the config file, even when invoked from elsewhere.
    "compilerOptions": {
      "strict": true, "target": "ESNext", "module": "esnext",
      "rootDir": "./src", "outDir": "src/build", "noEmitOnError": true,
    },
    "include": ["src/**/*.ts", "src/**/?.ts",],
    "exclude": ["**/*.test.ts", "src/ignored", "src/special.mts"],
    /* Explicit files survive exclusion and duplicates are emitted once. */
    "files": ["src/\u0061lpha.ts", "src/special.mts"],
  }`);
  run(['--project', 'nested project']);
  for (const name of ['alpha.js', 'deep/b.js', 'special.mjs']) {
    const emitted = readFileSync(path('src/build/' + name), 'utf8');
    assert.match(emitted, /export const/);
    assert.doesNotMatch(emitted, /:\s*(string|boolean|number)/);
  }
  write('tsconfig.json', '{"compilerOptions":{"noCheck":true,"outDir":"dist"},"include":["src/alpha.ts"]}');
  write('src/alpha.ts', 'const alpha: number = "unchecked";');
  run(['-p', 'nested project/tsconfig.json', '--noEmit']);
  assert.ok(!existsSync(path('dist')));
  run([], project);
  assert.ok(existsSync(path('dist/src/alpha.js')));
  write('tsconfig.json', '{"compilerOptions":{"noEmit":true},"files":["src/alpha.ts"]}');
  run(['-p', project], base, /TS2322/);
  assert.ok(!existsSync(path('src/alpha.js')));

  for (const [cfg, diagnostic] of [
    ['{"files":[]}', /TS18002/],
    ['{"include":["missing"]}', /TS18003/],
    ['{"include":["src/**"]}', /TS5010/],
    ['{"files":["src/missing.ts"]}', /TS6053/],
    ['{"files":["src/alpha.ts",}', /Expected a path/],
    ['{"compilerOptions":{"strict":false}}', /strict/],
    ['{"compilerOptions":{"target":"es5"}}', /target/],
    ['{"compilerOptions":{"declarationMap":true}}', /declarationMap/],
    ['{"extends":"other.json"}', /TS6053.*other\.json/],
  ]) {
    write('tsconfig.json', cfg);
    run(['-p', project], base, diagnostic);
  }
  write('cfg/base.json', '{"compilerOptions":{"module":"esnext","target":"es2022","rootDir":"../src","outDir":"../inherited","noEmit":true},"include":["../src/deep/b.ts"]}');
  write('cfg/flags.json', '{"compilerOptions":{"noEmit":false,"declaration":true}}');
  write('nested/tsconfig.json', '{"extends":["../cfg/base","../cfg/flags.json"]}');
  run(['-p', path('nested')]);
  assert.ok(existsSync(path('inherited/deep/b.js')));
  assert.ok(existsSync(path('inherited/deep/b.d.ts')));
  write('cfg/loop.json', '{"extends":"./other.json"}');
  write('cfg/other.json', '{"extends":"./loop.json"}');
  run(['-p', path('cfg/loop.json')], base, /TS18000/);
  run(['-p', base], base, /TS5057/);
  run(['-p', path('absent.json')], base, /TS5058/);
  run(['-p', project, path('src/alpha.ts')], base, /TS5042/);
  console.log('Project discovery, JSONC, output paths and option errors passed');
} finally {
  rmSync(base, { recursive: true, force: true });
}
