interface Pair { x: number; y: number; }
function sum(input: Pair): number {
  return input.x + input.y;
}
const pair: Pair = { x: 21, y: 13 };
const total: number = sum(pair);
