interface EventBox<T> { get(): T; provide(value: T): void }
function makeA() { return {kind:"a" as const, size:1}; }
function makeB() { return {kind:"b" as const, label:"name"}; }
type First = EventBox<ReturnType<typeof makeA>>;
type Second = EventBox<ReturnType<typeof makeB>>;
type Both = First | Second;
declare const x: EventBox<{kind:"b", label:string}>;
declare const y: EventBox<{kind:"b", label:number}>;
declare const unknownInput: EventBox<{kind:string}>;
const ok: Both = x;
const reverse: Second | First = x;
const bad: Both = y;
const invalid: Both = unknownInput;
const nullable: First | null = null;
const optional: Second | undefined = undefined;
const wrong: First | undefined = null;
function retain<T extends Both>(obj:T): T { return obj; }
declare const second: Second;
const same: Second = retain(second);
const incompatible: First = retain(second);
