interface Message { id: string }
interface RequestMsg extends Message { proof: string }
interface Other { value: number }
interface Protocol { process(msg: Message): string }
declare const narrowed: { process(msg: RequestMsg): string };
declare const asProperty: { process: (msg: RequestMsg) => string };
declare const unrelated: { process(msg: Other): string };
declare const badResult: { process(msg: RequestMsg): number };
const valid: Protocol = narrowed;
const valid2: Protocol = asProperty;
const invalid: Protocol = unrelated;
const invalid2: Protocol = badResult;
const invalid3: { process: (msg: Message) => string } = narrowed;
const invalid4: { process: (msg: Message) => string } = asProperty;
interface EventBase { id: string }
interface StateChange extends EventBase { changed: boolean }
interface Handler { process(oldEvent: StateChange, newEvent: EventBase): EventBase }
declare const opposite: { process(oldEvent: EventBase, newEvent: StateChange): StateChange };
const mixed: Handler = opposite;
const wrong: (oldEvent: StateChange, newEvent: EventBase) => EventBase = opposite.process;
