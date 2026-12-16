declare function flip(v: string): number;
declare function flip(v: number): string;
const bad: string = flip("s");
flip(true);
flip<string>(1);
flip(missing);
const failed: boolean = flip(false);

declare function map(n: number, f: (x: number) => string): string;
declare function map(s: string, f: (x: string) => number): number;
map("x", x => x.nope());
map("x", x => x.toUpperCase());
map("x", () => false);
map(1, 2);

declare function send(x: {name: string}): number;
declare function send(x: {name: number}): string;
send({name: false});
send({});
send({bad: 1});

declare function gap(x: string): number;
declare function gap(x: number, y: number, z: number): string;
gap(1, 2);
gap();
gap("x", 2, 3, 4);
gap(false);

declare function put<T extends string>(x: T): T;
declare function put<T extends number>(x: T): boolean;
put<boolean>(true);

declare function pair(left: string, right: string): number;
declare function pair(left: {x: number; y: number}, right: {z: string}): string;
pair({ x: true, y: false }, { z: 1 });
