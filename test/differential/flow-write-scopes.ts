let outer: number | string = 1;
const delayed = () => outer.toFixed();
outer = "changed";
const stable: number | string = 42;
const readStable = () => stable.toFixed();

function blockLocal(run: boolean) {
  if (run) {
    let choice: { count: number } | { text: string } = { count: 10 };
    const f = () => choice.count;
    choice = { text: "changed" };
    return f;
  }
}
function shadow(run: boolean) {
  let slot: number | string = 1;
  if (run) {
    let slot: number | string = 2;
    const f = () => slot.toFixed();
  }
  slot = "outer";
}
function nested() {
  let slot: number | string = 1;
  const immediate = (() => slot.toFixed())();
  const copied: typeof slot = slot;
  const readCopy = () => copied.toFixed();
  const delayed = (() => () => slot.toFixed())();
  slot = "changed";
  return delayed;
}
function functionScoped() {
  var item: number | string = 12;
  const immediate = (() => item.toFixed())();
  const delayed = () => item.toFixed();
}
function compound(item: string | number, yes: boolean) {
  if (yes) {
    item = 1;
    const f = () => item.toFixed();
  } else {
    item = "ok";
    const g = () => item.toUpperCase();
  }
  item = 2;
  const last = () => item.toFixed();
}
function loop(value: string | number) {
  for (let i = 0; i < 10; i++) {
    value = i;
    const within = () => value.toFixed();
  }
}
