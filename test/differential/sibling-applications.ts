interface Packet<T> { value: T }
interface Node1<T> { first: Packet<T>; last: Packet<T> }
interface Node2<T> { first: Node1<T>; last: Node1<T> }
interface Node3<T> { first: Node2<T>; last: Node2<T> }
interface PacketTypes { kind: string; data: string }
interface Service<T extends PacketTypes> { request: T; info: Node3<string> }
interface Config { request: { kind:"foo"; data:"ok" } | { kind: "bar"; data:"hi" }; info: Node3<"fixed"> }
type Items<T extends { request: PacketTypes }[]> = T[number] extends Service<infer S> ? S : never;
type Payload<T extends PacketTypes> = { [K in T as K['kind']]?: K['data'] }
declare const presentation: Payload<Items<Config[]>> | undefined;
const result: "ok" | "hi" | undefined = presentation?.foo ?? presentation?.bar;
const invalid: "ok" | undefined = presentation?.bar;

declare const tree: Node3<"one">;
const ok: { last: Node2<string>, first: Node2<string> } = tree;
const bad: { first: Node2<string>, last: Node2<number> } = tree;
declare const different: { first: Node2<"one">, last: Node2<1> };
const badInput: Node3<string> = different;
declare const a: unique symbol;
declare const b: unique symbol;
declare const keys: { first: Packet<typeof a>, last: Packet<typeof b> };
const badKey: Node1<typeof a> = keys;
type Alias1 = Packet<string>;
type Alias2 = Alias1;
declare const same: Packet<Alias1>;
const forwarded: Packet<Alias2> = same;
const distinct: Packet<Packet<number>> = same;
