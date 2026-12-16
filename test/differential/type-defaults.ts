interface Entity { label: string }
interface Named<T extends Entity = Entity> { get(): T }
type Pair<L, R = L> = { left: L, right: R };
type Mirror<T extends Entity> = Pair<T>;
function label<T extends Entity>(value: T): string { return value.label; }
function pair<T, U = T>(left: T, right: U): Pair<T, U> { return { left, right }; }
class Container<T extends Entity = Entity> {
  value: T;
  constructor(value: T) { this.value = value; }
  get(): T { return this.value; }
}
const left = { label: "a" };
const right = { label: "b" };
const both: Mirror<Entity> = pair<Entity>(left, right);
const named: Named = new Container(left);
const text: string = label(named.get()) + label(both.right);
