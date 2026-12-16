type Age = number;
const v = readLater();
const a: Age = 8;
function readLater(): number { return a }
const next: Age = later;
let later: Age = a;
let own: number = own;
const transform: (s: string) => string = (s: string): string => transform(s);
function outer(flag: boolean) {
  const x: number = 4;
  if (flag) {
    const y: number = x;
    let x: number = 3;
    x = "no";
  }
  let unset: number;
  if (flag) unset = x;
  return unset;
}
function testSwitch(code: number) {
  switch (code) {
    case 1: const label: string = "one"; break;
    case 2: return label;
    default: return "other";
  }
}
function useBefore() {
  let a: number = b;
  let b: number = 4;
  return a;
}
