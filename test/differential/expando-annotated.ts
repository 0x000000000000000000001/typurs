type Renderer = ((input: string) => string) & { settings?: { title?: string; enabled?: boolean } };
declare const render: (s: string) => string;
const plain: Renderer = render;
const mutable: Renderer = input => input;
mutable.settings = { title: "before", enabled: true };
mutable.settings = { title: "after" };

const invalid: Renderer = input => input;
invalid.settings = { title: 2 };
const extra: Renderer = input => input;
extra.settings = { title: "known", other: 2 };
const unrelated: Renderer = input => input;
unrelated.settings = { other: false };
let reassigned: Renderer = input => input;
reassigned.settings = { title: 3 };

type Counted = ((key: number) => number) & { count: number };
const valid: Counted = key => key;
valid.count = 1;
const indexed: Counted = key => key;
indexed["count"] = 2;
const wrong: Counted = key => key;
wrong.count = false;
const missing: Counted = key => key;
const independent: { size?: number } = render;
