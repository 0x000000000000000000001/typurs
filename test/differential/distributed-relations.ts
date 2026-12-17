type SymbolPart = 'a' | 'b' | 'c' | 'd' | 'e' | 'f' | 'g' | 'h' | 'i' | 'j' | 'k' | 'l';
type Identifier = `id-${SymbolPart}${SymbolPart}${SymbolPart}` | undefined;
type Stamp = { updated: number } | { verified: boolean };
function store(value: Identifier & Stamp, dest: Identifier | null) {
  const ordinary: Identifier = value;
  const text: string = value;
  const fallback: string | null | undefined = value;
  dest = value;
  const other: Identifier | null = value;
  dest = value;
}
type Small = `tag-${SymbolPart}${SymbolPart}` | undefined;
function storeSmall(value: Small & Stamp, dest: Small | null) {
  dest = value;
}
