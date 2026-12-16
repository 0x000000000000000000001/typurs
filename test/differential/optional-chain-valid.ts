interface Entry {
  nested: { name: string };
  tags: string[];
  details?: { score: number };
  format?: (s: string) => string;
}
export function lookup(data: Entry | null, i: number): string {
  const name = data?.nested.name ?? "none";
  const tag = data?.tags?.[i] ?? "";
  const score = data?.details?.score ?? 0;
  return data?.format?.(data.nested.name) ?? name + tag + score;
}
export function definite(data: Entry): number {
  return data?.nested.name.length;
}
export function invoke(fn?: (n: number) => string) {
  return fn?.(2) ?? "none";
}
export function guard(data: Entry | null): number {
  if (data?.details) return data.details.score;
  return 0;
}
function identity<T>(arg: T) { return arg; }
export const generic: number = identity?.<number>(3);
const active: Entry = { nested: { name: "demo" }, tags: ["a"], details: { score: 2 } };
export const missing = lookup(null, 0);
export const found = lookup(active, 0);
export const captured = guard(active);
