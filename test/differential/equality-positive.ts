function overlap(left: "open" | "closed", right: "open" | "queued"): boolean {
  return left === right;
}
function constrained<T extends "x" | "y">(value: T): boolean {
  return value == "y";
}
function generic<T>(value: T): boolean {
  return value !== "y";
}
enum State { Start, End }
function check(state: State): boolean { return state === 0x1; }
function missing(a: string | null, b: number | null): boolean { return a === b; }
let reads = 0;
function read(): number { return ++reads; }
const dynamic = `id:${read()}` === "id:1";
const cooked = `a${'\x62'}${-1}` === "ab-1";
const numeric = 1_000 === 0x3e8;
switch (`ok${2}`) { case "ok2": break; }
