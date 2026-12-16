class Point {
  x: number
  y = 0
  constructor(x: number) { this.x = x }
  sum(): number { return this.x + this.y }
}
class Box<T> {
  contents: T
  constructor(contents: T) { this.contents = contents }
  get(): T { return this.contents }
}
const point = new Point(1)
const sum: number = point.sum()
const b = new Box<string>("ok")
const wrong: number = b.get()
const bad = new Point("x")
class Bad { x: number; n: string = false; z(): number { return this.missing; } }
