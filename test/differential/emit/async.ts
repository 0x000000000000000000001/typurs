const order: string[] = [];
async function step<T>(x: T): Promise<T> {
  order.push("before");
  await Promise.resolve();
  order.push("after");
  return x;
}
const add = async (x: number): Promise<number> => (await step(x)) + 1;
class Reader {
  static async read() { return add(41); }
}
const pending = Reader.read();
order.push("pending");
export const answer = await pending;
export const recovered = await Promise.reject("oops").catch(() => "ok");
export const trace = order.join("/");
