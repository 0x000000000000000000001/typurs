// The last declaration of a name wins, as in the native offset table.
export const offsets = names => new Map(names.map((name, index) => [name, index]));
export const position = table => name => table.get(name) ?? -1;
export const uniqueCount = table => table.size;
