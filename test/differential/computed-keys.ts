declare const id: unique symbol;
declare const id2: unique symbol;
const same: typeof id = id;
const diff: typeof id = id2;
const sym: symbol = id;
interface Model { [id]: string; ['hello-world']: number; }
declare const model: Model;
const str: string = model[id];
const x: boolean = model[id];
const y: string = model[id2];
const n: string = model["hello-world"];
enum Fields { Key = "key", Count = "count" }
interface API {
  [Fields.Key]: number;
  [Fields.Count]: string;
}
declare const api: API;
const value: number = api.key;
const invalid: number = api.count;
