declare function dateToSeconds(date: Date): number;
declare function addSecondsToDate(date: Date, seconds: number): Date;
declare const countryCodes: Set<"AD" | "US" | "FR">;
const allCodes: ReadonlySet<string> = countryCodes;
const exists: boolean = countryCodes.has("US");
const start = new Date(Date.UTC(2024, 0, 1));
const copy = new Date(start);
const elapsed: number = Date.now() - dateToSeconds(copy) * 1000;
const end: Date = addSecondsToDate(copy, 60);
const text: string = end.toISOString();
const now: string = Date();
const numbers = new Set([1, 2]);
const both: Set<number> = new Set(numbers).add(3);
both.forEach((value, key, all) => all.has(key + value));
const map = new Map([["start", start], ["end", end]]);
const view: ReadonlyMap<string, Date> = map;
const date: Date | undefined = view.get("start");
const n: number = map.set("now", new Date()).size;
map.forEach((value, key, all) => all.set(key, value));
const payload = new Map<string | number, unknown>();
payload.set("enabled", true).set(1, {});
const cache: Map<string, number> = new Map([["key", 2]]);
function year(input: unknown) {
  if (input instanceof Date) return input.getFullYear();
  return 0;
}
function count(input: Set<string>|number) {
  if (input instanceof Set) return input.size;
  return 0;
}
