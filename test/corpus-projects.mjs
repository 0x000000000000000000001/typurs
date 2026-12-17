import assert from 'node:assert/strict';
import { splitProject } from '../tools/corpus-projects.mjs';
import { check } from '../tools/reference.mjs';

const path = name => '// @FileName: ' + name;
const split = (...lines) => splitProject(lines.join('\r\n'));
const first = path('models/value.ts');
const last = path('index.ts');
const input = split('\uFEFF// @target: ES2015', first, '', 'export const x = 3;', '',
  last, '// @module: commonjs', '', "import { x } from './models/value';", '// @ts-ignore', 'x++;');
assert.deepEqual(input.units, [
  { name: 'models/value.ts', text: 'export const x = 3;\n' },
  { name: 'index.ts', text: "import { x } from './models/value';\n// @ts-ignore\nx++;" },
]);
const config = JSON.parse(input.config);
assert.deepEqual(config.files, ['models/value.ts', 'index.ts']);
assert.equal(config.compilerOptions.module, 'esnext');
assert.equal(config.compilerOptions.strict, true);
const rooted = split(path('/src/types.d.ts'), path('/src/main.ts'),
  '/// <reference path="types.d.ts"/>', '  // @filename: ignored.ts');
assert.deepEqual(rooted.units[0], { name: 'src/types.d.ts', text: '' });
assert.equal(rooted.units[1].text, '/// <reference path="types.d.ts"/>\n  // @filename: ignored.ts');
assert.deepEqual(JSON.parse(rooted.config).files, ['src/main.ts']);
for (const trigger of ['// @noImplicitReferences: true', "import x = require('./models/value');"]) {
  assert.deepEqual(JSON.parse(split(first, last, trigger).config).files, ['index.ts']);
}
for (const file of ['../leak.ts', 'src/../other.ts', 'src/./other.ts', '/src/file.ts',
  'INDEX.ts', 'src//nested.ts', 'tsconfig.json', 'node_modules/lib/types.d.ts', 'C:\\file.ts']) {
  assert.equal(split(last, path(file)), null, file);
}
assert.equal(split(first), null);
assert.equal(split(first, last, '// @symlink: foo.ts'), null);
assert.equal(split(first, last, 'import "/outside";'), null);
assert.equal(split(first, last, 'bad\u0000data'), null);

// Keep message severity distinct from errors. Repeated diagnostics are
// significant, even without a source location.
const text = ['error TS6053: file not found', 'error TS6053: file not found',
  '  The file is in the program because', 'Makefile(1,2): message TS1450: detail',
  'Makefile(1,2): error TS1450: error'].join('\n');
const result = check({ path: process.execPath, args: ['-e',
  'console.error(process.argv[1]); process.exitCode = 2'] }, process.cwd(), text).result;
assert.deepEqual(result, { status: 2, diagnostics: [
  '<global> error TS6053', '<global> error TS6053', 'Makefile(1,2) TS1450', 'Makefile(1,2) message TS1450',
] });
console.log('Virtual project boundaries, root selection and diagnostic multiplicity passed');
