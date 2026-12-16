function total(rows: number[]): number {
  let sum = 0;
  for (const row of rows) {
    if (row < 0) continue;
    sum += row;
    if (sum > 100) break;
  }
  for (let i: number = 0; i < rows.length; i++) sum += rows[i];
  while (sum > 80) sum -= 10;
  do { ++sum; } while (sum < 10);
  return sum;
}
const count: number = total([1, 2, 3]);
function fail(): never { throw "bad"; }
for (const letter of "xyz") { const unit: string = letter; }
for (const key in { one: 1, two: 2 }) { const prop: string = key; }
function forever(): never { while (true) { for (;;) { break; } } }
function retry(): never { for (;;) { continue; } }
