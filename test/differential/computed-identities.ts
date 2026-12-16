declare const left: unique symbol;
declare const right: unique symbol;
const key = "name";
interface Fixed {
  [key]: string;
  name: string;
  [left]: string;
  [right]: number;
  "[left]": number;
}
interface Repeated { [Symbol.toStringTag]: string; [Symbol.toStringTag]: string }
interface Mixed { [left](): string; [left]: () => string }
interface First { [left](): number }
interface Second { [left](): string }
interface Both extends First, Second {}
interface Override extends First { [left](): string }
interface Merged { [right]: string }
interface Merged { [right]: number }
class RepeatedClass { [key] = 1; name = 2; static [key] = 3; }
