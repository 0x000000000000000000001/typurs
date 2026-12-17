interface EventSink<F> { result: ReturnType<F> }
interface EventSink<F extends () => number> { read: F }
interface DataBox<T extends string> { value: T }
interface DataBox<T = number> { read(): T }
interface DefaultFirst<U = string> {}
interface DefaultFirst<U extends number> {}
interface Unrelated<F> { invalid: ReturnType<F> }
interface Local<T extends string, K = number> { id: K }
interface Local<T> { missing: K }
interface Conflict<F extends () => number> { value: ReturnType<F> }
interface Conflict<F extends number> { also: ReturnType<F> }
type Invalid = EventSink<string>;
