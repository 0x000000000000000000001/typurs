const {count = "bad"}: {count?: number} = {};
const {label: renamed = 3}: {label: string} = {label: "ok"};
const {nested: {items = [false, null]}}: {nested: {items?: number[]}} = {nested:{}};
function check({ok = "x"}: {ok: boolean}) {}
const [value = false]: [number] = [1];
declare const data: { x:number; name:string } | { y:number; name: string };
const { x } = { ...data };
const copy = { id: 1, ...data, extra: true };
const good: string = copy.name;
const bad = copy.y;
const keywords = { while: 123 };
const { while: valid } = keywords;
