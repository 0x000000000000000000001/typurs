let s = ""; s++;
let n = 1; n += "x";
const c = 1; ++c;
for (const x of 3) { }
for (const x: string of [1]) x;
break;
continue;
for (const word of ["a", "b"]) {
  const count: number = word;
  function nested() { break; }
}
function mightReturn(condition: boolean): never { while (true) { if (condition) break; } }
