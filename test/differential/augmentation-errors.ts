declare global {
  const x: MissingType;
  interface Thing { field: MissingType; }
  export interface Box { value: number }
}
const val: Box = { value: 'bad' }
declare global {
  const local: number;
  export { local };
  export { globalThis as runtime, Array as Values };
  export type { Date as Timestamp, Unknown as Unbound };
  export {};
  export = local;
}
