interface Wait { state: "wait"; id?: string }
interface Done { state: "done"; id: string }
interface Action { state: "action"; kind: string }
interface Requested extends Action { kind: "request"; requestId: string }
interface Outcome { schemaState: Wait | Action | Done }
interface More extends Outcome { schemaState: Wait | Requested | Done }
declare const more: More;
const result: Outcome = more;
const state: Wait | Action | Done = more.schemaState;
type RecordOptions = { options: Record<string, unknown> }
type Options = { options: { mode: "a"; id: string; extra?:never } } | {options: {mode:"b"; id?:never; extra:number}};
declare const opts: Options;
const obj: RecordOptions = opts;
interface Service { register(o: RecordOptions): Promise<Outcome> }
declare class Custom { register(o: Options): Promise<More> }
const registry: Service = new Custom();
interface Different { schemaState: Wait | {state:"other"} }
declare const incompatible: Different;
const invalid: Outcome = incompatible;
const badService: Service = { register: async () => incompatible };
