class Secret {
  readonly id: number;
  private code = "hidden";
  protected count = 1;
  static readonly fmt = "text";
  constructor(n: number) { this.id = n; }
  read(other: Secret) { return other.code; }
  change(n: number) { this.id = n; }
}
class Derived extends Secret {
  getValue() { return this.count; }
  getHidden() { return this.code; }
  changeAgain() { this.id = 0; }
}
const a = new Secret(1);
a.id = 2;
a["id"] = 3;
Secret.fmt = "abc";
const x = a.code;
const y = a.count;
const z: string = a["code"];
const k: keyof Secret = "code";
const t: {code: string} = a;
class Other {private code = "hidden";}
const b: Other = a;
const copy = { ...a };
const v = copy.code;
class Closed {private constructor() {} static make() {return new Closed();}}
new Closed();
