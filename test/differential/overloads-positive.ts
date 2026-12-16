interface Options { mode?: "light" | "dark"; margin?: number; }
interface Compact extends Options { kind: "small" | "tiny"; }
interface Basic extends Options { kind?: "normal"; }
type Config = Compact | Basic;
declare function encode(canvas: {tag: string}, text: string, options?: Config): Promise<string>;
declare function encode(text: string, cb: (v: string) => void): void;
declare function encode(text: string, options?: Config): Promise<string>;
const url: Promise<string> = encode("data", {mode: "light", margin: 2});
const callback: void = encode("data", text => text.toUpperCase());
const canvas: Promise<string> = encode({ tag: "view" }, "data");
const noOptions: Promise<string> = encode("data");

declare function kind(value: string): "broad";
declare function kind(value: "special"): "specific";
const selected: "specific" = kind("special");
declare function put<T extends string>(x: T): T;
declare function put<T extends number>(x: T): boolean;
const bool: boolean = put(1);
const explicit: boolean = put<number>(2);

declare const callable: { (v: string): number; (v: number): string };
const text: string = callable(1);
declare const obj: { find(v: string): number; find(v: number): string };
const method: string = obj.find(1);
const indirect: number = obj["find"](method);
const chain: string = callable(callable(callable(2)));

declare function combine(n: number, x: number): number;
declare function combine(n: number, x: string): string;
const pair = [2, "value"] as const;
const value: string = combine(...pair);
