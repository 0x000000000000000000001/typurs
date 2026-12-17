class Choice {
  constructor(n: number);
  constructor(s: string);
  constructor(public value: string | number | boolean) {}
  convert(n: number): string;
  convert(s: string): number;
  convert(value: number | string | boolean): string | number {
    return typeof value === "number" ? "ok" : 1;
  }
}
class Child extends Choice {}
class Forward extends Choice {
  constructor(flag: boolean) { super(flag); }
}
const child = new Child("a");
const converted: number = child.convert("abc");
const wrong: string = child.convert("abc");
new Choice(true);
new Child();
child.convert(false);
class Missing { constructor(id: number); }
class Mismatch { constructor(id: number); constructor(value: string) {} }
class Modifiers { protected constructor(id: string); constructor(id: string) {} }
class Duplicate { constructor(); constructor() {} constructor() {} }
class Invalid {
  constructor(public x: number);
  constructor(x: number) {}
}
class DuplicateMethod {
  pick(): number;
  pick() { return 1; }
  pick() { return 2; }
}
