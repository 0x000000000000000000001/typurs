interface Value { label?: string; }
type Data = Partial<Record<string, number>>;
declare const mixed: { x?: number; y?: number; };
const valid: Data = mixed;
const invalid: Value = mixed;
declare const f: () => void;
const stillWrong: Value = f;
const allowed: { [K in string]?: boolean } = { foo: true };
type Dictionary = { [K in string]?: string };
const okay: Dictionary = { message: "valid" };
