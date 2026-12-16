const result = {[Symbol.search](text:string) {return 1}, [Symbol.match](text:string) {return "ok";}};
const found:string = result[Symbol.search]("");
const bad:number = result[Symbol.match]("");
const val = {...result};
const extra:boolean=val[Symbol.match]("");
