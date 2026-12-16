export enum Access {
  Read = 0b1,
  Write = 1 << 1,
  Execute = Write << 1,
  All = Read | Access.Write | Access["Execute"],
  WithoutWrite = All & ~Write,
  Alias = WithoutWrite,
  Next,
  Top = 1 << 31,
  Signed = Top >> 1,
  Unsigned = Top >>> 0,
  Inverse = -1 >>> 1,
  Wrapped = 4294967297 ^ 3,
  Fraction = 7.5 & 3,
  Mixed = 1 | 2 ^ 3 & 4 << 1 + 1,
  Negative = (-17 % 5) * 2 - 1,
  Divided = (All + 1) / 4,
  Power = 2 ** 3 ** 2,
  Tiny = 2 ** -3,
}
export enum Message {
  Prefix = 'item',
  Item = Prefix + 3,
  Alias = Message.Item,
  Label = `${Prefix}:${1 + 2}`,
  Escaped = "line\n" + '"quote"',
}
export const permissions: Access = 7;
export const text: Message = Message.Label;
