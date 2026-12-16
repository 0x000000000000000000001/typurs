function noType(...xs) {}
function invalid(...xs: number) {}
function notLast(...xs: string[], n: number) {}
function option(...xs?: string[]) {}
function sum(...xs: number[]): number { return xs.reduce((a,b) => a+b, 0) }
const wrong = sum(1,"a")
