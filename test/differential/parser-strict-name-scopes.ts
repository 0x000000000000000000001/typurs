class Panel {
  handle(value: public) {}
  use() {
    function nested(value: private) {}
    const package = 1;
  }
}
function outside(value: public) {}
declare function ambient(value: private): void;
type Bad = { []: number };
