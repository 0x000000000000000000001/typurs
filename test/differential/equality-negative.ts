type Light = "bright" | "dim";
function specific<T extends Light>(value: T): boolean { return value === "off"; }
function disjoint(left: "go" | "stop", right: "yes" | "no") { return left != right; }
enum Color { Red = 3, Green = 9 }
function invalid(c: Color): boolean { return c === 5 || c === Color.Red && c === Color.Green; }
function captured() {
  for (const index = 1; index < 3;) {
    const callback = () => index;
    if (index == 2) return callback();
    break;
  }
}
const wrong = `path ${'\u0041'}` === "path B";
switch (`id:${-2}`) { case "id:2": break; case "id:-2": break; }
