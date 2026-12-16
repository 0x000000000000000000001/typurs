value = 1;
let value: string | number = "later";
const invalid: number = value;
const outside = 1;
{
  outside = true;
  let outside: string | boolean = "inside";
  const bad: boolean = outside;
}
function guard() {
  if (typeof input === "string") return;
  let input: string | number = "hello";
  const incorrect: number = input;
}
function memberGuard() {
  if (entry.kind === "later") return;
  const entry: { kind: "now" } | { kind: "later" } = { kind: "later" };
  const incorrect: "now" = entry.kind;
}
function objectGuard() {
  if (typeof item === "object") return;
  let item: { id: number } | number = { id: 1 };
  const incorrect: number = item;
}
counter++;
let counter: number = 1;
sum += 1;
let sum: number = 1;
fixed = 3;
const fixed: number = 2;
let initial: number = (initial = 1);
