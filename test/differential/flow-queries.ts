function factory(x: string | number) {
  if (typeof x !== "string") return;
  const fn = (arg: typeof x) => arg.toUpperCase();
  const annotated: { (arg: typeof x): void } = () => {};
  annotated(4);
  return fn;
}
factory(1)?.("x");
factory(1)?.(4);

function local() {
  const scale = 10;
  return (x: typeof scale) => x;
}
local()(10);
local()(20);

function mutable(value: string | number) {
  if (typeof value !== "string") return;
  const f = function (x: typeof value) { return x; };
  (function (param: typeof value) { value.toUpperCase(); })(42);
  value = 42;
  return f;
}
mutable(1)?.(2);

function moved(value: string | number) {
  value = "after";
  return (x: typeof value) => x;
}
moved(4)("other");
moved(4)(4);

function declaration(value: number | string) {
  if (typeof value !== "number") return;
  function hoisted(x: typeof value) { return x.toFixed(); }
  hoisted("not narrowed");
  const leaf = (x: typeof value) => x.toFixed();
  function unrelated(value: number | string) { value = "shadow"; }
  return leaf;
}
declaration(1)?.("bad");

function bindMembers(source: string | number) {
  if (typeof source !== "string") return;
  const item: { value: typeof source, accept(arg: typeof source): void } = {
    value: source, accept() {}
  };
  item.value = 42;
  item.accept(42);
}
