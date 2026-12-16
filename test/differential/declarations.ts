declare function identity<T>(arg: T): T;
declare const input: string;
const first: string = identity(input), second: number = first.length;
const bad: string = second;
