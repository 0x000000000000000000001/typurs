type A<X = Y, Y = string> = X;
type B<T = T> = T;
type C<T = string, U> = T;
type D<T extends string = number> = T;
type E = D<boolean, number>;
function pair<T, U = T>(x:T, y:U):U { return y }
const x = pair<string>("x", 1);
const y = pair<number,string,boolean>(1,"x");
