import { fileURLToPath } from 'node:url';

// Empty global interfaces required by TypeScript --strict --noLib. Both
// compilers see the same declarations, including the generic Array type.
export const globals = `interface Array<T> {}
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

// Make the exact inputs available for target-side profiling.
if (process.argv[1] === fileURLToPath(import.meta.url)) {
  process.stdout.write(workload(Number(process.argv[2] ?? 1000), process.argv.includes('--minimal'),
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
