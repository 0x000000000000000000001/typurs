const rows: Array<number> = [2, -4, 5, 6];
let total = 0;
for (const n of rows) {
  if (n < 0) continue;
  total += n;
}
for (let i: number = 0; i < rows.length; i++) total += rows[i];
while (total < 29) ++total;
do { total--; } while (total > 21);
export const result = <number>total * 2;
