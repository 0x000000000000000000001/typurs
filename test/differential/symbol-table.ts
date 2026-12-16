interface Packet { enabled: boolean; readonly title: string; size: number }
const packet: Packet = { title: "outer", enabled: true, size: 12 };
const other = packet;
const summary: string = packet.title;
function nested(item: Packet): string {
  const title = item.title;
  {
    const packet: { size: boolean } = { size: false };
    const flag: boolean = packet.size;
    const scoped: number = packet.size;
  }
  const bytes: number = packet.size;
  return title;
}
{
  const packet = { title: 3 };
  const broken: boolean = packet.title;
}
const restored: number = packet.size;
const missing = nested({ title: "x", size: 3 });
const extra = nested({ size: 1, title: "", enabled: false, other: 2 });
const wrong = nested({ enabled: 1, title: "txt", size: 2 });
function lookup<T>(input: T, by?: number): T { return input; }
const exact = lookup<Packet>(packet, 1);
const inferred: Packet = lookup(packet);
const incompatible: boolean = lookup(packet.title, 3);
const arity = lookup<Packet, boolean>(packet, 1);
function join(prefix: string, ...args: string[]) { return prefix; }
const valid = join("head", "tail");
const invalid = join("head", 0);
