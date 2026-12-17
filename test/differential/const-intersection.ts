interface Entry { format: string }
interface Sink<T extends Entry> { input: T }
declare function connect<T extends Entry, const S extends Sink<T>>(s: {output: T} & S): S;
declare function convert<T extends Entry, S extends Sink<T>>(s: {output: T} & S): S;
const source = {format: "text"} as const;
const a = connect({output: source, input: {format: "text"}, active: true});
const active: true = a.active;
const bad: false = a.active;
const b = convert({output: source, input: {format: "text"}, active: true});
const c = connect({output: source, input: {format: "jpg"}});
