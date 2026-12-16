type Broken<X> = X extends infer V ? Missing : V;
type Corrupt<V> = infer No;
type Invalid = { [K in boolean]: K };
type BadShape<T> = { [P in keyof T as boolean]: T[P] };
type BadKey<T> = { [P in T]: string };
type Empty = { [P in "a"] };
type F<T> = T extends (infer V)[] ? V : never;
type InvalidValue = { [K in "a" | "b"]: Missing };
