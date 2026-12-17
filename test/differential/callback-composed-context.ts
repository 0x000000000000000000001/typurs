type Numeric = (id: number) => string;
type Ordinal = (rank: number) => number;
type Textual = (word: string) => string;
const show: Numeric | Ordinal = n => n.toFixed();
const lost: Numeric | Textual = n => n;
const both: Numeric & Textual = value => value.trim();
const bad: Numeric & Ordinal = value => value.toFixed();
const set: Iterable<Numeric> = [x => x.toFixed()];
const badSet: Iterable<Numeric> = [x => x.trim()];

declare let maybe: Numeric | undefined;
const fallback = maybe ?? (v => v.toFixed());
const other = maybe || (v => v + 1);
const invalid = maybe || (v => v.trim());
const unrelated = maybe && (v => v);
const delayed: Numeric = (function() { return (() => n => n.toFixed())(); })();
const wrong: Numeric = (() => n => n.trim())();
