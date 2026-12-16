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
