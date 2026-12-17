type Details<T> = {
  -readonly [K in keyof T as T[K] extends { data: unknown } ? K : never]?: T[K]
};
type RecordShape = { readonly row: { data: number }, ignored: string };
const details: Details<RecordShape> = {};
details.row = { data: 0 };
const n: number = details.row.data;
details["row"] = { data: 2 };
const other: number = details.row.data;

const options: { enabled?: boolean; label?: string; amount?: number } = {};
options.enabled = false;
const enabled: boolean = options.enabled;
options.label = "";
const label: string = options["label"];
options.amount = 0;
const amount: number = options.amount;
declare const numeric: number;
options.amount = numeric;
const stored: number = options.amount;
declare function choose(): string;
options.label = choose();
const called: string = options.label;
