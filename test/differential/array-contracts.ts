class Codes extends Array<number> implements ReadonlyArray<number> { valid = true; }
const row = new Codes(3);
row.push(1);
row.push("x");
const valid: boolean = row.valid;
const asArray: number[] = row;
const wrong: string[] = row;
interface Names extends ReadonlyArray<string> {}
const names: Names = ["A", "B"];
names.push("C");
class Missing implements ReadonlyArray<number> {}
class WrongKind extends Array<number> implements Array<string> {}
declare class Overloaded<T> implements Array<T> {
  concat(items: T[]): T[];
  concat(item: T): T[];
}
declare class WrongPop implements Array<number> { pop(): string; }
class WrongLength extends Array<string> { length = "x"; }
