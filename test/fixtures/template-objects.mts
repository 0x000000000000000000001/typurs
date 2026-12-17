let prior: TemplateStringsArray | undefined;
export function capture(parts: TemplateStringsArray, value: string): string {
  const match = prior === parts;
  prior = parts;
  return parts.raw[0] + ":" + parts[0] + ":" + value + ":" + match;
}
function identity<T>(pieces: TemplateStringsArray, value: T): T { return value; }
function site(n: number) {
  return capture`row\n${identity<string>`cell:${n.toFixed(0)}`}`;
}
export const first = site(20);
export const second = site(22);
export const escaped = String.raw`a\n${1 + 2}b`;
export const cooked = identity<number>`value=${42 as number}`;
class Holder { value = 42; }
function create(parts: TemplateStringsArray) { return Holder; }
export const built = new create`holder`().value;
