declare function wrap<T>(item: T): { value: T };
declare function collect<T>(...items: T[]): { value: T };
declare function tuple<T extends unknown[]>(...args: T): T;
declare function select<T>(tag: T): T extends true ? 1 : 0;
declare function pair<T, U>(a: T, b: U): [T, U];

const fixed = 2 as const;
const annotated: "k" = "k";
const inferred = true;
const exact = wrap(fixed);
const flag = wrap(true as const);
const text = wrap("key" as "key");
const known = collect(1 as const, 2 as 2);
const mixed = collect(1 as const, 2);
const reversed = collect(2, 1 as const);
const packed = tuple(annotated, 2, true as true, fixed);
const choice = select(true as const);
const both = pair(true, "b" as const);
const rest = collect("a" as const, "b" as const);

const okExact: 2 = exact.value;
const okFlag: true = flag.value;
const okText: "key" = text.value;
const okKnown: 1 | 2 = known.value;
const okPacked: ["k", number, true, 2] = packed;
const okChoice: 1 = choice;
const okBoth: [boolean, "b"] = both;
const okRest: "a" | "b" = rest.value;

const badFlag: false = flag.value;
const badKnown: 1 = known.value;
const badMixed: 1 | 2 = mixed.value;
const badReversed: 1 | 2 = reversed.value;
const badInferred: true = wrap(inferred).value;
const badChoice: 1 = select(true);
const badBoth: true = both[0];

// An ordinary identity call, conditional or satisfies expression can
// preserve a singleton temporarily without making it non-widening.
declare function identity<T>(value: T): T;
declare const condition: boolean;
const fromCall = identity("x");
const fromChoice = condition ? "x" : "x";
const checked = "x" satisfies string;
const fixedAlias = fixed;
let flexible = wrap(fromCall).value;
flexible = "other";
let elements = tuple(fromChoice, checked);
elements = ["other", "other"];
const kept: 2 = wrap(fixedAlias).value;
const badCall: "x" = wrap(fromCall).value;
const badCondition: "x" = wrap(fromChoice).value;
const badChecked: "x" = wrap(checked).value;
