class Parent {
  name = "base";
  static description = "parent";
  get size() { return this.name.length; }
  format() { return this.name; }
}
class Derived extends Parent {
  declare name: string;
  static label = super.description;
  invoke = () => this.after;
  optionalRead = this.optional;
  optional?: number;
  after = 1;
  assigned: number;

  constructor(flag: boolean) {
    const defer = () => this.format();
    if (flag) super();
    else super();
    this.assigned = super.size;
    defer();
  }
  format() { return super.format(); }
}
class Safe {
  item: number;
  constructor(flag: boolean) {
    if (!flag) throw new Error();
    this.item = 1;
  }
}
class Replacement {
  value = 1;
  constructor() { return {value: 2}; }
}
const numeric: number = new Derived(true).invoke();
