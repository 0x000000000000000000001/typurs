type List = any[]
type Constructor<T = object> = new (...args: List) => T

function count<BaseType extends Constructor>(Base: BaseType) {
  return class extends Base {
    visits = 0
    constructor(...args: List) {
      super(...args)
    }
  }
}

class Box<T> {
  constructor(public value: T) {}
}
class NamedBox extends count(Box)<string> {}
const item = new NamedBox("ok")
const label: string = item.value
const countNow: number = item.visits

interface Point<T> { value: T }
interface Factory {
  new (): Point<boolean>
  new <T>(value: T): Point<T>
}
declare function create(): Factory
class Unit extends create()<number> {}
const size: number = new Unit(5).value
