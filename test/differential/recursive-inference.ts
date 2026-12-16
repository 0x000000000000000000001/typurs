interface Tree<T> { next: Tree<Tree<T>>; item: T }
function walk<T>(tree: Tree<T>): void { walk(tree); }
interface Branch<A, B> { sub: Branch<Branch<A, B>, B>; item: A; tag: B }
function label<A, B>(root: Branch<A, B>): B { return root.tag; }
declare const root: Branch<Tree<string>, number>;
const n: number = label(root);
