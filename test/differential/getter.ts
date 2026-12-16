export default interface Shape { get name(): string; get age():number; set age(v:number); set active(v:boolean); get(): string; set: number; }
declare let a: Shape;
a.name = "b";
a.age = 10;
a.age = false;
a.active = "hello";
const x: string = a.age;
const y: boolean = a.active;
