type Ctor = new (...args: any[]) => object
function badSignature<T extends Ctor>(Base: T) {
  return class extends Base {
    constructor(first: number) { super(first) }
  }
}
function fixed<T extends new (n: number) => object>(Base: T) {
  return class extends Base {}
}
function scalar<T extends new (...args: any[]) => string>(Base: T) {
  return class extends Base {}
}
function ordinary<T>(Base: T) {
  return class extends Base {}
}
type Broken = new (...args?: any[]) => object
function optional<T extends Broken>(Base: T) {
  return class extends Base {}
}

class Locked { private constructor() {} }
class Public {}
declare const Both: typeof Public & typeof Locked
new Both()
class Derived extends Both {}
declare const inconsistent: { new (s: string): {id: string}; new (n: number): {id: number} }
class Inconsistent extends inconsistent {}

class Source { label = "ok"; private slot = 1 }
function collide<T extends Ctor>(Base: T) {
  return class extends Base { private slot = 2 }
}
const Impossible = collide(Source)
new Impossible().label
