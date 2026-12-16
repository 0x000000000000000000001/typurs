class A {
  private readonly x = 1;
  public readonly y = 2;
  private static x1: string;
  static readonly count = 2;
  private read() { return this.x; }
  get value(): number { return this.x; }
}
class B extends A {
  count() { return this.value; }
}
class C { protected constructor() {} }
class D extends C { constructor() {super();} }
const a = new A();
const x: 2 = a.y;
const c: 2 = A.count;
a.value = 2;
a.x = 3;
a.read();
new C();
new D();
class E extends A { private x = 1; }
