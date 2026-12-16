interface EventBase { id: string }
interface StateChange extends EventBase { changed: boolean }
interface Handler<T> { process(oldEvent: StateChange, newEvent: T): EventBase; prop: (oldEvent: StateChange, newEvent: T) => EventBase }
declare const opposite: { process(oldEvent: EventBase, newEvent: StateChange): StateChange };
type Saved = Handler<EventBase>['process'];
type S<T> = Handler<T>['process'];
type Via<A> = S<A>;
const saved: Saved = opposite.process;
const also: Via<EventBase> = opposite.process;
const strict: Handler<EventBase>['prop'] = opposite.process;
const bad: Saved = (left: EventBase, right: StateChange) => 1;
const wrong: (oldEvent: StateChange, newEvent: EventBase) => EventBase = opposite.process;
