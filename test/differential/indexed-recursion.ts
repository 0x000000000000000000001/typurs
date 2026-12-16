interface Arrays { 
  [key: string]: string | undefined
  [i: number]: string
}
type Table = { 0: number; "q": boolean; name: string };
type Row = Table["name" | 0];
const number: Row = 2;
const badRow: Row = false;
const key: keyof Table = 0;
const badKey: keyof Table = "0";
function byKey<T, K extends keyof T>(obj:T, key:K): T[K] { return obj[key] }
const value: string = byKey({ n: 1, s: "a" }, "s");
interface Rec { item: number; next?: Rec }
const rec: Rec["item"] = "str";
type PickField<T, K extends keyof T> = T[K];
type Next = PickField<Rec,"next">;
const next: Next = undefined;
const wrong: PickField<Rec,"wrong"> = 2;
type Forward = keyof { value: Forward };
type Cycle = keyof Cycle;
type Self = { x: Self }["x"];
const v: Self = 2;
type Chain = { child: Chain["child"] };
declare const chain: Chain;
const observed: string = chain.child;
interface Pair { left: Pair["right"]; right: Pair["left"]; }
interface List { next?: List; head: number }
type Head = List["head"];
const goodHead: Head = 3;
type PickOne = { self: PickOne; other: string }["other"];
const goodString: PickOne = "hello";
