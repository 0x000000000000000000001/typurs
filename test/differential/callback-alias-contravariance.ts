type Sink<T> = (value: T) => void;
type OptionalSink<T> = Sink<T> | undefined;
declare const broad: Sink<string>, start: Sink<"start">, stop: Sink<"stop">;
declare const maybeBroad: OptionalSink<string>, maybeStop: OptionalSink<"stop">;

declare function both<T>(a: Sink<T>, b: Sink<T>): T;
declare function optional<T>(a: OptionalSink<T>, b: OptionalSink<T>): T;
const a: "start" = both(broad, start);
const b: "start" = both(start, broad);
const c: "stop" = optional(maybeBroad, maybeStop);
const d: "stop" = optional(stop, broad);
const wrong: "stop" = both(broad, start);
both(start, stop);

declare function compose<S, R>(fn: (value: S) => R): (values: S[]) => R[];
const lengths = compose(<Extra>(value: string, extra?: Extra) => value.length);
const result: number[] = lengths(["ok"]);
lengths([1]);

declare function pair<A, B>(a?: A, b?: B): B;
const rest: (...words: string[]) => string = pair;
const conflict: (...values: number[]) => string = pair;

type Indirect<T> = Sink<T>;
declare function viaAlias<T>(a: Indirect<T>, b: Indirect<T>): T;
declare const first: Indirect<string>, second: Indirect<"stop">;
const specific: "stop" = viaAlias(first, second);
