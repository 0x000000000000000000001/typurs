// F-bounded constraints must see the candidate's actual property names.
type Audit<T> = { [K in keyof T as `${Extract<K, string>}Ref`]: number };
declare function audit<T extends Audit<T>>(value: T): T;
const draft = { order: 1 };
audit(draft);
audit({ line: 12 });
declare function flags<T extends { [K in keyof T]: boolean }>(input: T): T;
const valid = flags({ selected: true, disabled: false });
flags({ selected: true, disabled: 1 });

// Structural expansion of a phantom type cannot recover its arguments.
interface Witness<A, B extends A> {}
type Payload<A, W> = W extends Witness<A, infer B> ? B : never;
type Ref = Witness<number, 9>;
const correct: Payload<number, Ref> = 9;
const wrong: Payload<number, Ref> = 8;
const invalid: Payload<string, Witness<string, string>> = 12;
const choice: Payload<number, Ref | Witness<number, 10>> = 10;
const unavailable: Payload<number, Ref | Witness<number, 10>> = 11;
