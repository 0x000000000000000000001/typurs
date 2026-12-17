interface Readings { value: number }
interface Names { [k: string]: number }
interface Positions { [k: number]: number }
type Alias = Readings;
declare const reading: Readings;
declare const copy: Alias;
declare const data: {value: number};
declare const names: Names;
declare const positions: Positions;
const missing: Positions = reading;
const unknowns: Record<string, unknown> = reading;
const alias: Names = copy;
const wrong: Names = positions;
const numeric: Positions = names;
const fromObject: Names = data;
const wildcard: Record<string, any> = reading;
interface Extended extends Names { timestamp: number }
declare const values: Extended;
const inherited: Names = values;
