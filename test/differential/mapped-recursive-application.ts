type Rebuild<T> = { [P in keyof T]: Rebuild<Rebuild<T[P]>> };
type Tree<A> = { branch: { left: { tree: { next: { data: A } } } } };
declare const before: Rebuild<Tree<number>>;
const valid: Rebuild<Tree<number>> = before;
const invalid: Rebuild<Tree<string>> = before;

type Values<T> = { [P in keyof T as "same"]: boolean };
declare const flag: Values<true>;
const retained: true = flag;
const bad: number = flag;
