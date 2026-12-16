type Job<T> = Promise<T>;
type Client = { load: (id: number) => Promise<{ label: string }> };

export async function label(client: Client, id: number): Job<string> {
  const data = await client.load(id);
  return data.label.trim();
}

const load: (id: number) => Promise<{ label: string }> = async id => ({ label: id.toFixed() });
const withClient = async (id: number): Promise<string> => label({ load }, id);
const identity = async <T>(job: Promise<T>) => await job;
const nested: Promise<string> = identity(Promise.resolve(withClient(42)));
const alias: PromiseLike<string> = nested;
const value: Awaited<Job<string>> = await alias;
const direct: number = await 42;

const jobs: Promise<number>[] = [1, 2].map(async n => n * 2);
const total: number[] = await Promise.all(jobs);
const chain: string = await Promise.resolve(1)
  .then(async n => n.toFixed())
  .catch(() => "fallback")
  .finally(() => {});
const wrapped: number = await new Promise<number>(resolve => resolve(1));
await new Promise<void>(resolve => resolve());

class Reader {
  static async get(id: number): Promise<string> { return withClient(id); }
  async() { return 1; }
}
const obj = { async read() { return Reader.get(1); } };
const maybe = async function (ok: boolean) {
  if (ok) return obj.read();
  return undefined;
};
const result: string | undefined = await maybe(true);
const async = (n: number) => n + 1;
const ordinary: number = async(2);
