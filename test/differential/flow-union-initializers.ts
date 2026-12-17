type Input = { kind: "point", x: number } | { kind: "label", text: string };
function elements() {
  const value: string | number = 1;
  value.toFixed();
  value.toUpperCase();
  const literal: 1 = value;
  let row: Input = { kind: "point", x: 1 };
  row.x;
  row.text;
  row = { kind: "label", text: "ok" };
  row.x;
  row.text;
  const list: readonly number[] | undefined = [42];
  list.push(1);
  const position: number = list[0];
}

type Direction = "left" | "right";
const startAt: Direction = "left";
class Control {
  direction = startAt;
  static initial = startAt;
}
const current = new Control();
const next: Direction = current.direction;
current.direction = "right";
Control.initial = "right";

function loop(start: 0 | 1) {
  let active: 0 | 1 = 0;
  while (true) {
    if (active === 1) break;
    active = start;
  }
}

function reset(numbers: number[]) {
  let slot: number | boolean | string = true;
  for (slot of numbers) {
    slot = slot.toFixed();
  }
}
