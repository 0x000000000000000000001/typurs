interface Numeric<T extends number> { x:T }
interface Generic<T> { x:T }
interface List<T extends number> extends Array<T> {}
type A = Numeric<A extends {} ? 1:0>;
type B = Numeric<B extends string ? 2:1>;
type C = Numeric<string extends C ? 2:1>;
type D = Numeric<number extends 1 ? D : 1>;
type E = Numeric<E extends {} ? 'abc' : 0>;
type F = List<F extends {} ? number : number>;
type G = List<G extends {} ? 1:0>;
type H = List<1>;
type I = List<I extends number ? 2:1>;
type J = List<J extends string ? 2:1>;
type K = Numeric<K extends K ? 1:0>;
type L = Numeric<L extends Numeric<infer N> ? N : 0>;
type M = Numeric<keyof M>;
type N = Numeric<1 | (N extends {} ? 2:1)>;
type O = Numeric<1 | (O extends {} ? 2:'wrong')>;
