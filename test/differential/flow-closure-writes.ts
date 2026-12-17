function later(input: number | string) {
  if (typeof input !== "string") return;
  const before = () => input.toUpperCase();
  input = 1;
  const after = () => input.toFixed();
  return { before, after };
}
function hoisted(input: number | string) {
  if (typeof input !== "string") return;
  function read() { return input.toUpperCase(); }
  return read;
}
function shadow(input: number | string) {
  if (typeof input !== "string") return;
  const read = () => input.toUpperCase();
  function assign(input: number | string) { input = "other"; }
  return read;
}
function nested(input: number | string) {
  if (typeof input !== "string") return;
  function mutate() { input = 2; }
  const read = () => input.toUpperCase();
  return read;
}
