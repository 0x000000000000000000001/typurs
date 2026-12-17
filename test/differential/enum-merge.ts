export enum Bits { Read = 1, Write = 2 }
export const original = Bits;
export enum Bits { Both = Read | Bits.Write, Shift = Both << 1 }
export enum Bits { Idle, Next }
const ready: Bits.Both = 3;
const zero: 0 = Bits.Idle;
const next: 1 = Bits.Next;

export enum Label { Prefix = "log" }
export enum Label { Value = Label["Prefix"] + ":" + 7 }

export namespace Registry {
  enum Code { Local = 50 }
  enum Code { Another = Local + 1 }
  export const privateValue = Code.Another;
}
export namespace Registry {
  export enum Code { Start = 4 }
}
export namespace Registry {
  export enum Code { Next = Start + 1, Last = Registry.Code.Start + 2 }
}
const key: Registry.Code.Next = Registry.Code.Next;

export function choose(n: number): number {
  switch (n) {
    case 0:
      enum Tag { First = 11 }
    case 1:
      enum Tag { Second = First + 1 }
      return Tag.Second;
    default:
      return 0;
  }
}

export function local(): number {
  enum Bits { Read = 10 }
  enum Bits { Extra = Read + 1 }
  {
    enum Bits { Read = 20 }
    enum Bits { Extra = Read + 2 }
    const inner: 22 = Bits.Extra;
  }
  return Bits.Extra;
}
