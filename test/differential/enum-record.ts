enum Key {
  First,
  Last,
}
enum Mode {
  Read = "r",
  Write = "w",
}
type A = Record<Key, number>;
const missing: A = {};
const one: A = { 0: 0 };
const ok: A = { 0: 1, 1: 2 };
const other: Record<Mode, boolean> = { r: true };
const right: Record<Mode, boolean> = { r: false, w: true };
const empty: Record<Mode.Read, boolean> = {};
enum Alias {
  Zero = 0,
  Nil = 0,
}
const alias: Record<Alias, number> = {};
const value: Record<Alias, number> = { 0: 42 };
