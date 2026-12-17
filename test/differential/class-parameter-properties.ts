class Point<T> {
  constructor(public readonly x: T, protected y: T = x, private moves = 0) {}
  position() { return this.y; }
  step() { return ++this.moves; }
}
class Pixel extends Point<number> {
  constructor(public color: string, public override readonly x: number) {
    super(x);
  }
  distance() { return this.x + this.y; }
}
const pixel = new Pixel("blue", 1);
const value: number = pixel.position();
const count: number = pixel.step();
const bad: string = pixel.x;
pixel.x = 2;
pixel.y;
pixel.moves;
class Unready {
  constructor(public name: string) {}
  cached = this.name;
}
class BeforeSuper extends Point<string> {
  constructor(public name = this.x) { super("initial"); }
}
class BadProperty {
  constructor(public ...args: string[]) {}
  method(private id: number) {}
}
