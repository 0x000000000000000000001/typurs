interface Leaf { label: string }
interface Layer extends Array<Tree> {}
type Tree = Leaf | Layer;
const valid: Tree = [[{ label: "oak" }]];
const invalid: Tree = [[{ label: "oak", extra: 2 }]];
const mixed: number[] | string[] = [1, "two"];
const missing: ReadonlyArray<Leaf> | null = [{ label: "oak", hidden: true }];
const booleans: boolean[] | undefined = [1];
const handlers: false | { show: (x: number) => string }[] = [{ show: x => x.toFixed() }];

declare function choose<T>(xs: T[]): T;
const bottom: never = choose([]);
choose([]).x;
const items: never[] = [];
items[0].toString();
