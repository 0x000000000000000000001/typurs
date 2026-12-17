interface Options { label?: string; }
const make = () => ({label: "ok"});
const other = {count: 1};
const invalid: Options = other;
const invalidClass: Options = class { count = 1 };
const missingCall: Options = make;
const okClass: Options = class { static label = "ok"; };
const empty: Options = {};
const open: Options = {} as Record<string, number>;
const absent: Options | number = other;
const mismatch: Options = {label: true};
function use(o: Options) {}
use(other);
interface Extra extends Options { flag?: boolean; }
const left: Options & {count: number} = other;
const overlap: Extra = {label: "yes"};
const noOverlap: Extra = other;
const wrongType: Extra = {label: 2};
type Content = { type?: "text" } | { type?: "image" };
const item: { [key: string]: Content } | Content = {1: {type: "text"}};
declare class Hidden { private member(); }
type Payload = { tag: "value", data: number } | { data: string };
const viaOtherBranch: Payload = { tag: "value", data: "ok" };
