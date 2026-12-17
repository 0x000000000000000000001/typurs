import { fileURLToPath } from 'node:url';

// Minimal global interfaces required by TypeScript --strict --noLib. Both
// compilers see the same declarations, including the generic Array type.
function globalInterfaces(array) {
  return `interface Array<T> {${array}}
interface Boolean {}
interface CallableFunction {}
interface Function {}
interface IArguments {}
interface NewableFunction {}
interface Number {}
interface Object {}
interface RegExp {}
interface String {}
`;
}

export const globals = globalInterfaces('');

export function workload(size, minimal = false, negative = false) {
  if (!Number.isSafeInteger(size) || size < 1) throw new Error('size must be a positive integer');
  const chunks = [
    minimal ? globals : '',
    'interface Point { x: number; y: number; }\n',
    'function scale(p: Point, by: number): number { return (p.x + p.y) * by; }\n',
  ];
  for (let i = 0; i < size; i++) {
    const x = (31 * i + 13) % 997;
    const y = (73 * i + 17) % 991;
    const factor = negative && i === size - 1 ? '"oops"' : String((i % 7) + 1);
    chunks.push(`const point${i}: Point = { x: ${x}, y: ${y} };\n`);
    chunks.push(`const score${i}: number = scale(point${i}, ${factor});\n`);
  }
  return chunks.join('');
}

// Measure a complete structural comparison. A different type on the last
// field of the target invalidates the assignment after all preceding fields.
export function mappedFile(size, minimal = false, negative = false) {
  if (!Number.isSafeInteger(size) || size < 1) throw new Error('size must be a positive integer');
  const input = [], expected = [];
  for (let i = 0; i < size; i++) {
    const name = 'item' + i;
    const type = ['string', 'number', 'boolean'][i % 3];
    input.push(`  ${i % 3 ? '' : 'readonly '}${name}${i % 5 ? '' : '?'}: ${type};\n`);
    expected.push(`  ${name}: ${negative && i === size - 1 ? 'never' : type};\n`);
  }
  return (minimal ? globals : '') +
    'interface Source {\n' + input.join('') + '}\n' +
    'interface Target {\n' + expected.join('') + '}\n' +
    'type RequiredFields<T> = { -readonly [P in keyof T]-?: T[P] };\n' +
    'declare const record: RequiredFields<Source>;\n' +
    'const validated: Target = record;\n';
}

// Model selecting fields from an inline schema. Require every retained
// property, including the last one, to have its own literal type.
export function filteredFile(size, minimal = false, negative = false) {
  if (!Number.isSafeInteger(size) || size < 2) throw new Error('size must be at least two');
  const input = [], expected = [];
  for (let i = 0; i < size; i++) {
    const active = (size - i) % 2 !== 0;
    input.push(`  item${i}: { enabled: ${active}; data: { value: ${i} } };\n`);
    if (active) expected.push(`  item${i}: ${negative && i === size - 1 ? 'never' : i};\n`);
  }
  return (minimal ? globals : '') +
    'type Schema = { [name: string]: { enabled: boolean; data: { value: number } } };\n' +
    'type Values<T extends Schema> = {\n' +
    '  [K in keyof T as T[K] extends { enabled: true } ? K : never]: T[K]["data"]["value"]\n' +
    '};\n' +
    'declare const selected: Values<{\n' + input.join('') + '}>;\n' +
    'interface Expected {\n' + expected.join('') + '}\n' +
    'const validated: Expected = selected;\n';
}

// Exercise a table assembled from a tuple of different record types. The
// discriminant supplies the key. Two projections of each payload use the
// same tuple, with different type arguments and different output types.
export function indexedFile(size, minimal = false, negative = false) {
  if (!Number.isSafeInteger(size) || size < 2) throw new Error('size must be at least two');
  const records = [], names = [], reads = [];
  for (let i = 0; i < size; i++) {
    const name = 'Row' + i;
    const value = ['number', 'boolean'][i % 2];
    names.push(name);
    records.push(`type ${name} = { tag: "code${i}"; props: { data: ${value}; label: string } };\n`);
    reads.push(`const label${i}: string | undefined = labels.code${i};\n`);
    const expected = negative && i === size - 1 ? 'string' : value;
    reads.push(`const value${i}: ${expected} | undefined = values.code${i};\n`);
  }
  // Tuple indexing needs Array's numeric index signature under --noLib.
  return (minimal ? globalInterfaces('[index: number]: T') : '') +
    'interface Model { tag: string; props: { data: unknown; label: unknown } }\n' +
    'type Table<T extends Model, K extends keyof Model["props"]> = {\n' +
    '  readonly [I in T as I["tag"]]?: I["props"][K]\n' +
    '};\n' + records.join('') +
    'type Rows = [' + names.join(', ') + '];\n' +
    'declare const values: Table<Rows[number], "data">;\n' +
    'declare const labels: Table<Rows[number], "label">;\n' +
    reads.join('');
}

// Make the exact inputs available for target-side profiling.
if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const make = process.argv.includes('--indexed') ? indexedFile
    : process.argv.includes('--filtered') ? filteredFile : process.argv.includes('--mapped') ? mappedFile : workload;
  process.stdout.write(make(Number(process.argv[2] ?? 1000), process.argv.includes('--minimal'),
    process.argv.includes('--negative')));
}

// A dependency chain exercises lookup through private aliases. Every level
// repeats the same public names. Only the bottom layer has string and
// number values, so stopping at any intermediate layer fails the check.
export function chainFiles(depth, width, minimal, negative) {
  if (!Number.isSafeInteger(width) || width < 1) throw new Error('Need at least one type per module');
  if (depth < 2) throw new Error('Need at least two modules in the chain');
  const files = {
    'tsconfig.json': JSON.stringify({
      compilerOptions: { strict: true, skipLibCheck: true, pretty: false,
        target: 'esnext', module: 'esnext' },
      files: minimal ? ['main.ts', 'globals.ts'] : ['main.ts'],
    }),
  };
  if (minimal) files['globals.ts'] = globals;
  const ids = Array.from({ length: width }, (_, i) => 'Record' + i);
  const imports = ids.map(k => k + ' as Prior' + k).join(', ');
  for (let i = 0; i < depth; ++i) {
    const lines = i ? ['import type { ' + imports + ' } from "./step' + (i - 1) + '.js";'] : [];
    for (const [j, key] of ids.entries()) {
      const field = i > 0 ? 'boolean' : j % 2 ? 'number' : 'string';
      lines.push('export interface ' + key + ' { value: ' + field + '; ' +
        (i ? 'prev: Prior' + key + '; ' : '') + '}');
    }
    files['step' + i + '.ts'] = lines.join('\n') + '\n';
  }
  const lines = [
    'import type { ' + ids.join(', ') + ' } from "./step' + (depth - 1) + '.js";',
    'function text(s: string): string {return s;}',
    'function numberValue(n: number): number {return n;}',
  ];
  for (const [j, key] of ids.entries()) {
    lines.push('declare const row' + j + ': ' + key + ';');
    const wantNumber = (j % 2 === 1) !== (negative && j === width - 1);
    const check = wantNumber ? 'numberValue' : 'text';
    lines.push(check + '(row' + j + '.prev'.repeat(depth - 1) + '.value);');
  }
  files['main.ts'] = lines.join('\n') + '\n';
  return files;
}
