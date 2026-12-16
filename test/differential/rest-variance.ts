const f: (...args: number[]) => void = (a: number, b: number) => {};
const g: (...args: number[]) => void = (a: number, b: string) => {};
const h: (x: number, ...args: string[]) => void = (...args: number[]) => {};
const i: (x: number, ...args: number[]) => void = (...args: number[]) => {};
