class Base {
  x: number = 4;
  twice(): number { return this.x * 2; }
}
class Child extends Base {
  extra = 3;
  total(): number { return this.twice() + this.extra; }
}
const result: number = new Child().total();
