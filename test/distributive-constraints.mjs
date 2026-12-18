import { withDiagnostics } from './check-diagnostics.mjs';

function mapping(value, modifier = '') {
  return `type Row = { values:string };
    type Result<P,R extends Record<keyof P,Row> = { [K in keyof P]${modifier}: ${value} }> = R;`;
}

function nested(domain) {
  return `type Flag<T> = T extends string ? T extends "yes" ? 1:2:3;
    type Need<U extends ${domain}> = U;
    type Result<T> = Need<Flag<T>>;`;
}

function recursion(fallback) {
  return `type Row = { values:string };
    type Rec<C extends Record<string,Row>,S> = S extends Row ? Rec<C,C[keyof C]> : ${fallback};
    type Need<T extends Row> = T;
    type Result<C extends Record<string,Row>,S> = Need<Rec<C,S>>;`;
}

function names(depth, value, capture = true) {
  const subject = `Paths<Obj,${depth}>`;
  return [
    'type Join<K,P> = K extends string|number ? P extends string|number ? `${K}.${P}` : never : never;',
    'type Paths<T,N extends number,D extends number[]=[]> = N extends D["length"] ? never :',
    '  T extends object ? { [K in keyof T] : T[K] extends object ? K extends string|number',
    '    ? `${K}` | Join<`${K}`, Paths<T[K], N, [1,...D]>> : never : never }[keyof T] : never;',
    'type Obj = {foo:{bar:{baz:{value:number}}},id:string};',
    `type Output = ${capture ? subject + ' extends infer R ? R : never' : subject};`,
    `const x:Output = '${value}';`,
  ].join('\n');
}

const cases = [
  [`type PickText<T> = T extends string ? T : never;
    function select<T>(x: PickText<T>) {
      const ok: string | undefined = x;
      const bad: number | undefined = x;
    }`, [2322]],
  [`type Read<F extends {A:unknown},A> = F extends {type:unknown} ? (F & {A:A})['type'] : never;`],
  [`type Read<F,A> = F extends {type:unknown} ? ({A:A} & F)['type'] : never;`],
  [`type Read<T> = T extends {a:string} ? (T & {b:number})["a"] : never;
    const value:Read<{a:string}>=42;`, [2322]],
  [`type Read<F extends {A:string}|{A:number}> = (F & {b:string})["A"];`],
  [nested('1|2|3')],
  [nested('1|3'), [2344]],
  [nested('1|2'), [2344]],
  [recursion('never')],
  [recursion('number'), [2344]],
  [mapping('Row')],
  [mapping('{ values:number }'), [2344]],
  [mapping('Row', '?'), [2344]],
  [mapping('{values:K}'), [2344]],
  [`type Test<P,K,R extends Record<keyof P,K> = {[K in keyof P]:K}> = R;`, [2344]],
  [`type Box={a:number};type Test<P,R extends Record<keyof P,Box>={[K in keyof P as "foo"]:Box}>=R;`, [2344]],
  [`type Row={values:string};type Wrap<T extends Row>={values:T["values"]};
    type Test<C extends Record<string,Row>,P extends C,R extends Record<keyof P,Row>={[K in keyof P]:Wrap<P[K]>}>=R;`],
  [`type Schema=boolean | Readonly<{items?:Schema;extra?:Schema}>;
    type Clean<T extends Schema>=T extends {items:Schema} ? T extends {extra:Schema} ? T:T&{extra:true} :T extends boolean ? T:Omit<T,'extra'>;
    type Test<S extends Schema,R extends Schema=Clean<S>>=R;`],
  [`type Id<T>=T extends infer R?R:never;
    function f<T>(x:T){const y:Id<T>=x;}`, [2322]],
  [`type Id<T>=T extends infer R?R:never;
    function f<T>(x:Id<T>){const y:T=x;}`, [2322]],
  [`type Values<X,T> = { [K in keyof X]:X[K] extends object ? T|'a' : never }[keyof X];
    type U<T>=Values<{a:{},b:number},T> extends infer R ? R:never;
    function f<T>(t:T){const x:U<T>='a';}`, [2322]],
  [names(2,'foo.bar')],
  [names(2,'foo.bar.baz'), [2322]],
  [names(3,'foo.bar.baz')],
  [names(3,'foo.id'), [2322]],
  [names(3,'id'), [2322]],
  [names(2,'foo.bar',false)],
  [names(2,'foo.id',false), [2322]],
];

withDiagnostics('distributive-constraints', verify => {
  for (const [source, codes] of cases) verify(source, codes);
  console.log(`Checked ${cases.length} distributive constraint cases.`);
});
