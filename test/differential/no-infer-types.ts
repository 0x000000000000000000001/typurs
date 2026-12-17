function unwrap<T>(value: NoInfer<T>): T { return value; }
function wrap<T>(value: T): NoInfer<T> { return value; }
declare let record: NoInfer<{ key: string }>;
const value: string = record.key;
const invalid: number = record.key;
let wrongKey: keyof NoInfer<{ id: number }> = "name";
declare let tagged: NoInfer<{ kind: "a"; id: number } | { kind: "b"; name: string }>;
if (tagged.kind === "a") {
  const id: number = tagged.id;
}

type Candidate<T> = T extends [infer E, NoInfer<infer E>] ? E : never;
const matched: Candidate<[1, 1]> = 1;
const mismatched: Candidate<[1, 2]> = 1;
type Ignored<T> = T extends NoInfer<{ value: infer U }> ? U : never;
declare let ignored: Ignored<{ value: number }>;
const unbound: number = ignored;

type Missing = NoInfer;
type Excess = NoInfer<number, string>;
type Unresolved = NoInfer<NotDeclared>;
