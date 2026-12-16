interface Producer<out A> { produce(): A }
interface Consumer<in A> { consume: (a:A)=>void }
interface Cell<in out A> { value: A }
interface Bad<out T> { use: (v:T)=>void }
type F<in X> = (x:X)=>void;
type BadFn<const T> = T[];
type BadUnion<out V> = V | string;
type Named<out> = out;
interface Box<const T> { v:T }
function f<in T>(p:T) { return p; }
declare let c: Cell<string | number>;
declare let d: Cell<string>;
c=d;
d=c;
