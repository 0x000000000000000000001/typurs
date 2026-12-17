declare function choose<T extends string>(options: readonly T[], fallback: NoInfer<T>): T;
const color = choose(["red", "green"], "red");
const chosen: "red" | "green" = color;
choose(["red", "green"], "blue");

type CheckOnly<T> = NoInfer<{ item: T }>;
declare function decode<T>(input: CheckOnly<T>): T;
const unresolved = decode({ item: 1 });
const unknownResult: number = unresolved;
const fromContext: number = decode({ item: 1 });
const wrongContext: string = decode({ item: 1 });
const explicit = decode<number>({ item: "wrong" });

declare function validate<T extends string>(
  literal: T, alternatives: NoInfer<T>[], record: { name: NoInfer<T> }
): void;
validate("ok", ["ok"], { name: "ok" });
validate("ok", ["other"], { name: "ok" });
validate("ok", ["ok"], { name: "other" });

declare function consume<T>(callback: (input: NoInfer<T>) => void, value: T): void;
consume((input: number) => {}, 1);
consume((input: string) => {}, 1);
declare function supply<T>(input: T, fallback: () => NoInfer<T>): T;
supply({ x: 1, y: 2 }, () => ({ x: 1, y: 2 }));
supply({ x: 1, y: 2 }, () => ({ x: 1 }));

declare function collect<T>(...values: NoInfer<T[]>): T;
const result = collect(1, 2);
const unchecked: number = result;

declare const encoded: CheckOnly<number>;
const again = decode(encoded);
const sameAlias: number = again;
