type Ten = [1,2,3,4,5,6,7,8,9,10];
type Repeat<T extends readonly unknown[]> = [...T,...T,...T,...T,...T,...T,...T,...T,...T,...T];
type Hundred = Repeat<Ten>;
type Thousand = Repeat<Hundred>;
type Half = [...Thousand,...Thousand,...Thousand,...Thousand,...Thousand];
type Under = [...Half,...Thousand,...Thousand,...Thousand,...Thousand];
type AtLimit = readonly [...Half,...Half];
type Over = [marker: "x", ...left: Half, ...right: Half];
type Applied = Repeat<Thousand>;
type Nested = [0, ...Repeat<Thousand>];
declare const rows: Half;
const plain = [...rows, ...rows];
const tuple = [...rows, ...rows] as const;
const contextual: [1, ...number[]] = [...rows, ...rows];

type Tile<L extends number, T extends string[] = ["a","b"]> =
  T["length"] extends L ? T : Tile<L, [...T, ...T]>;
type Eight = Tile<8>;
const exact: Eight["length"] = 8;
const wrong: Eight["length"] = 4;
type Unreachable = Tile<7>;
