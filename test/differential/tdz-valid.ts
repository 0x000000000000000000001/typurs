function setLater() { total = 2; }
function incrementLater() { total++; }
let total: number = 0;
setLater();
incrementLater();
let pending: number;
pending = 1;
pending += 2;
const value: number = pending;
function narrowLater(item: number | string) {
  if (typeof item === "string") return;
  const narrowed: number = item;
}
const callback: () => number = () => captured;
let captured: number = 1;
