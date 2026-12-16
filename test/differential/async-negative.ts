async function plain(): number { return "x"; }
async function wrong(): Promise<number> { return Promise.resolve("x"); }
async function missing(): Promise<string> {}
async function partial(ok: boolean): Promise<string> { if (ok) return "a"; }
async function like(): PromiseLike<number> { return 42; }
const mismatch = async (): Promise<string> => 42;
const late: (n: number) => Promise<string> = async n => n;
const nested = async () => { const f = () => await 42; };
function sync() { return await Promise.resolve("x"); }
const raw: Promise = Promise.resolve();
const incompatible: Promise<string> = Promise.resolve(42);
const forgotAwait: number = Promise.resolve(42);
const wrongValue: string = await Promise.resolve(42);
const badArgument = Promise.resolve<number>("x");
const badExecutor = new Promise<number>(resolve => resolve("x"));
const missingArgument = new Promise<number>(resolve => resolve());
const badCallback = Promise.resolve(1).then(x => x.nope());
const invalid = { then: () => {} };
const badThen = await invalid;
async function badReturn() { return invalid; }
type Loop = { then(cb: (v: Loop) => void): void };
declare const loop: Loop;
const circular = await loop;
class Bad { async constructor() {} }
