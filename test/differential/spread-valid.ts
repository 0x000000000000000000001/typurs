export const record = { id: 21, meta: { tag: "ok" }, enabled: true };
export const { id: identifier, meta: { tag }, ...flags } = record;
export const [first, , ...tail] = [1, 2, 3, 4];
function add(base: number, ...numbers: number[]): number {
  let total = base;
  for (const n of numbers) total += n;
  return total;
}
const digits = [...tail, 5];
export const total = add(first, ...digits);
export const doubled = [{ x: 2 }, { x: 4 }].map(({x}) => 2 * x);
export const read = ({ value: amount, name = tag }: { value: number; name?: string }) => ({ amount, name });
export const details = { ...read({ value: total }), ...flags, name: "result" };
export function apart([x, ...xs]: number[]) { return {x, xs}; }
export const { x, xs } = apart(digits);
function pair(a: number, b: string) { return b + a; }
export const text = pair(...[1, "n"]);
export const chars = [...text];
