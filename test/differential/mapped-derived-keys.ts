interface Entry { format: string; payload: { input: unknown } }
interface Legacy extends Entry { format: "legacy"; payload: { input: { label: string } } }
interface Recent extends Entry { format: "recent"; payload: { input: { code: number } } }
type Payload<T extends Entry[]> = { [K in T[number] as K['format']]?: K['payload']['input'] };
type One = Payload<[Legacy]>;
type Both = Payload<[Legacy, Recent]>;
const legacy: One = { legacy: { label: "yes" } };
const both: Both = { legacy: { label: "yes" }, recent: { code: 5 } };
const label: string | undefined = legacy.legacy?.label;
const invalid = legacy.missing;
const wrong: One = { legacy: { label: 12 } };
const extra: One = { other: { label: "no" } };
