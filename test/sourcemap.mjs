import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { SourceMap } from 'node:module';
import { tmpdir } from 'node:os';
import { dirname, join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-sourcemap-'));
const path = name => join(cwd, name);
const put = (name, text) => {
  mkdirSync(dirname(path(name)), { recursive: true });
  writeFileSync(path(name), text);
};
const read = name => readFileSync(path(name), 'utf8');
function run(args, expected) {
  const proc = spawnSync(cli, args, { cwd, encoding: 'utf8', timeout: 30000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = proc.stdout + proc.stderr;
  if (expected) {
    assert.notEqual(proc.status, 0);
    assert.match(output, expected);
  } else {
    assert.equal(proc.status, 0, output);
    assert.equal(output, '');
  }
}

// Node's independent v3 decoder must locate each retained token exactly,
// even when a previous edit erased lines or shifted a UTF-16 column.
function verify(output, input, tokens) {
  const js = read(output);
  const ts = read(input);
  const map = JSON.parse(read(output + '.map'));
  const name = output.split('/').at(-1);
  assert.equal(map.version, 3);
  assert.equal(map.file, name);
  assert.equal(map.sourceRoot, '');
  assert.deepEqual(map.sources, [relative(dirname(path(output)), path(input))]);
  assert.deepEqual(map.names, []);
  assert.ok(js.endsWith('//# sourceMappingURL=' + encodeURIComponent(name) + '.map\n'), js);
  const decoder = new SourceMap(map);
  function point(text, word) {
    const pos = text.indexOf(word);
    assert.notEqual(pos, -1, word + ' missing from ' + text);
    const lines = text.slice(0, pos).split(/\r\n|[\r\n\u2028\u2029]/);
    return [lines.length - 1, lines.at(-1).length];
  }
  for (const word of tokens) {
    const [line, column] = point(js, word);
    const entry = decoder.findEntry(line, column);
    assert.deepEqual([entry.generatedLine, entry.generatedColumn], [line, column], word);
    assert.deepEqual([entry.originalLine, entry.originalColumn], point(ts, word), word);
  }
  return js;
}

try {
  const primary = 'src/deep/space #🍱.mts';
  const main = 'out/deep/space #🍱.mjs';
  put('src/values.mts', [
    'export interface Data { value: number }',
    'export const item = 11;',
    'export const unused = 0;',
    'export default function extra(x: number) { return x; }',
  ].join('\n'));
  put(primary, [
    'import extra, {',
    '  type Data, unused,',
    '  item as renamed',
    '} from "../values.mjs";',
    'interface Gone {',
    '  field: number;',
    '}',
    'const astral = "😄"; const value: number = 1234;',
    'export const payload: {',
    '  value: number',
    '} = { value: extra(renamed) };',
    'enum Mode { Small, Large } const after: string = "after";',
    'const objectFactory = () => ({ value: 12345 as number } as Data); const afterCast = objectFactory();',
    'const projected = (afterCast as Data).value; const afterProjection = projected;',
    'export const ended = 22;' + '\u2028' + 'export const next = 33;',
    'export const template = `first',
    'second 😄 ${after}`;',
    '/*' + '😀'.repeat(650) + '*/ const final = 55;',
    'export { type Data, renamed as forwarded };',
  ].join('\r\n'));
  // The angle-bracket form is only valid in .ts. Preserve coverage for
  // both generated parentheses and redundant groups that disappear.
  put('src/plain.ts', [
    'const one: number = 42;',
    'const two = 84;',
    'const factory = () => <{ id: number }>{ id: 987 }; const nextItem = factory();',
    'const key = (<{ id: number }>nextItem).id; const tail = key;',
  ].join('\r'));
  put('src/empty.ts', 'type Only = string;');
  const inputs = [primary, 'src/plain.ts', 'src/empty.ts', 'src/values.mts'];
  run(['--sourceMap', '--outDir', 'out', '--rootDir', 'src', ...inputs]);
  const js = verify(main, primary, [
    'import', 'extra', 'item', 'renamed', 'from', '"../values.mjs"', 'astral',
    '1234', 'payload', 'extra(renamed)', 'after', '"after"', 'ended', 'next',
    'template', 'second', 'final', 'forwarded', 'objectFactory', '12345', 'afterCast',
    'projected', 'afterProjection',
  ]);
  assert.match(js, /import extra, \{ item as renamed \} from/);
  assert.doesNotMatch(js, /unused|Data|interface/);
  verify('out/plain.js', 'src/plain.ts', ['one', '42', 'two', '84', '987', 'nextItem', 'tail']);
  verify('out/empty.js', 'src/empty.ts', []);
  verify('out/values.mjs', 'src/values.mts', ['item', '11', 'unused', 'extra', 'return']);

  put('src/default.mts', 'import { default as call, type Data } from "./values.mjs"; export const total = call(3);');
  run(['--sourceMap', 'src/default.mts']);
  assert.match(verify('src/default.mjs', 'src/default.mts', ['default', 'call', 'total']),
    /import \{ default as call \} from/);

  run(['--outDir', 'without', '--rootDir', 'src', ...inputs]);
  assert.equal(read('without/deep/space #🍱.mjs') + '\n', js.split('//# sourceMappingURL=')[0]);
  assert.ok(!existsSync(path('without/plain.js.map')));
  put('src/throw.mts', [
    'interface Erased {',
    '  value: string;',
    '}',
    'const empty: any = null;',
    'export const crash: string = empty.missing;',
  ].join('\n'));
  put('base.json', '{"compilerOptions":{"sourceMap":true,"outDir":"dist","rootDir":"src"}}');
  put('tsconfig.json', '{"extends":"./base","files":["src/throw.mts"]}');
  run(['--project', '.']);
  verify('dist/throw.mjs', 'src/throw.mts', ['empty', 'crash', 'missing']);
  function frame(output) {
    const thrown = spawnSync(process.execPath, ['--enable-source-maps', output],
      { cwd, encoding: 'utf8', timeout: 10000 });
    assert.ifError(thrown.error);
    assert.equal(thrown.status, 1, thrown.stderr);
    const location = thrown.stderr.match(/src\/throw\.mts:(\d+):(\d+)/);
    assert.ok(location, thrown.stderr);
    return location[0];
  }
  const location = frame('dist/throw.mjs');
  assert.equal(location, 'src/throw.mts:5:36');
  if (reference) {
    const proc = spawnSync(reference, ['--project', '.', '--outDir', 'tsc'],
      { cwd, encoding: 'utf8', timeout: 30000 });
    assert.ifError(proc.error);
    assert.equal(proc.status, 0, proc.stdout + proc.stderr);
    assert.equal(location, frame('tsc/throw.mjs'));
  }
  run(['--sourceMap', 'false', '--outDir', 'disabled']);
  assert.ok(!existsSync(path('disabled/throw.mjs.map')));
  assert.doesNotMatch(read('disabled/throw.mjs'), /sourceMappingURL/);
  run(['--noEmit', '--outDir', 'nothing']);
  assert.ok(!existsSync(path('nothing')));
  run(['--declaration', '--emitDeclarationOnly', '--outDir', 'types']);
  assert.ok(existsSync(path('types/throw.d.mts')));
  assert.ok(!existsSync(path('types/throw.mjs.map')));
  put('src/invalid.ts', 'const invalid: number = "text";');
  run(['--ignoreConfig', '--sourceMap', '--noEmitOnError', 'src/invalid.ts'], /TS2322/);
  assert.ok(!existsSync(path('src/invalid.js.map')));
  put('tsconfig.json', '{"extends":"./base","compilerOptions":{"sourceMap":false},"files":["src/plain.ts"]}');
  run([]);
  assert.ok(!existsSync(path('dist/plain.js.map')));
  run(['--sourceMap', 'true']);
  verify('dist/plain.js', 'src/plain.ts', ['one', 'two']);
  console.log('source maps and Node stack traces passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
