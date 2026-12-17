type Signal = "yes" | "no";
export const match = (key: Signal, amount: number) => options[key].includes(amount);
export function color() { return colors.red; }
const options = { yes: [1,2], no: [0] };
const colors = { red: 1, blue: 2 };
export const f = () => g();
const g = () => h;
const h = "ok";
export function name(x: number) { return x; }
const x = "no";
const wrong: string = match("yes", 42);
const invalid: boolean = color();
const bad: number = f();
const ok: number = name(1);
function shadowed() {
  const local = (colors: string) => colors.length;
  const colors = { length: false };
  return local("word");
}
const size: number = shadowed();
const tdz = delayed;
const delayed = "ready";
