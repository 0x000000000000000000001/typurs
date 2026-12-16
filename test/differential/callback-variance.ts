interface Entity { id: string }
interface UserData extends Entity { address: string }
interface Source<T> { watch(cb: (v: T) => void): void }
interface Out<T> { watch(cb: () => T): void }
declare const base: Source<Entity>, specific: Source<UserData>;
const ok: Source<Entity> = specific;
const bad: Source<UserData> = base;
declare const parentOut: Out<Entity>, childOut: Out<UserData>;
const one: Out<Entity> = childOut;
const two: Out<UserData> = parentOut;
