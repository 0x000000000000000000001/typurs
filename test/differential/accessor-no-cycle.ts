const annotated = { get x(): number { return this.x; } };
const contextual: { x: number } = { get x() { return this.x; } };
const setter = { get x() { return this.x; }, set x(v: number) {} };
const closed = { get x() { return () => this.x; } };
const returned = { get self() { return returned; } };
const referenced = { get x() { return this.read; }, read() { return this.x; } };
const unused = { get x() { const value = this.x; return 42; } };
const unusedClosure = { get x() { const read = () => this.x; return 42; } };
const shadow = { get x() { const shadow = { x: 1 }; return shadow.x; } };
const explicit = { get x() { const value: number = this.x; return value; } };
const getter = { get x() { return this.y; }, get y(): number { return this.x; } };
class Separate {
  static get x() { return 1; }
  get x() { return Separate.x; }
}
