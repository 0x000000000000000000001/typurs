const text: string = String(123);
const num: number = Number("123");
const flag: boolean = Boolean(null);
const convert = String;
const empty: string = convert();
const another: number = convert(2);
const result: string = Number.isFinite(1);
const result2: string = String.fromCharCode(65,66);
const result3: string = String.fromCodePoint(65);
String.fromCharCode("invalid");
const result4: string = Number.parseInt("FF",16);
const value: String = new String("hi");
const wrong: string = new String("hi");
const valid: String = text;
const len: number = value.length;
const b: boolean = new Boolean(1).valueOf();
const n: number = new Number("123").valueOf();
const capital: string = value.toUpperCase();
function custom(String:(n:number)=>boolean){ const bad:string = String(3); }
