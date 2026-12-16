interface BaseEvent { type: string }
interface Ping extends BaseEvent { type: "ping"; payload: number }
interface Pong extends BaseEvent { type: "pong"; payload: boolean }
declare function listen<E extends BaseEvent>(kind: E["type"], listener: (event: E) => void | Promise<void>): E;
const onPing = (event: Ping) => {};
const good = listen("ping", onPing);
const id: number = good.payload;
const bad: string = good.payload;
listen("pong", onPing);
listen("ping", (event: Ping) => {});
listen("ping", (event: Pong) => {});
declare function consume<T>(handler: (arg: T) => void): T;
const q: number = consume((v: string) => {});
declare function use<T>(handler: (arg: T) => void, arg: T): T;
const n: number = use((v: string | number) => {}, 1);
const wrong = use((v: boolean) => {}, 1);
declare function both<T>(handler: (arg: T) => T): T;
const m: number = both((v: string | number) => 1);
declare function nested<T>(options: { handler: (arg: T) => void }): T;
const k: string = nested({ handler: (arg: number) => {} });
