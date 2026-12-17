type Item = {value:number};
type Form<T> = { primary?: T, backup?: T };
declare const payload: Form<any['data']['field']> | undefined;
const item: Item | undefined = payload?.primary ?? payload?.backup;
if (item) { item.value; item.invalid; }
declare const alternatives: {value:number, extra:boolean} | undefined;
const other:Item | undefined = alternatives;
if (other) { other.value; other.extra; }
type Data = { count: number };
declare const choices: {count: number, tag: string} | {value: number, tag: string};
const out: Data | Item | undefined = choices;
if (out) out.tag;
