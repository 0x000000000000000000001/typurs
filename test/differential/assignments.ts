let count = 0;
function touch(): number { return ++count; }
let x: number | undefined;
x ??= touch();
x ||= touch();
x &&= 42;
const defined: number = x;
let y = -512;
y >>= 2;
y <<= 1;
let z = y >>> 4;
const shifted = 1 << 2 + 1;
const rem = 64 >> 1 >> 1 % 6;
enum E { X, Y }
E.Y++;
let maybe: string | undefined;
maybe ??= 4;
const fixed = 1;
fixed ||= 3;
