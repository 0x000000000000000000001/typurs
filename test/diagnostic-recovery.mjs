import { withDiagnostics } from './check-diagnostics.mjs';

withDiagnostics('diagnostic-recovery', verify => {
  verify(`declare let ok:boolean;
let a:number|string|boolean;
ok ? a="x" : a=1; const yes:string|number=a; const no:boolean=a;
let b:number|string|boolean;
(b="abc") || (b=2); const byes:string|number=b; const bno:boolean=b;
let c:number|string|boolean;
(c="") && (c=3); const cyes:string|number=c; const cno:boolean=c;
let d:number|string|boolean;
ok && (d=2); const dno:number=d;`, [2322, 2322, 2322, 2322, 2454]);

  verify(`declare function isNumber(a:string|number): a is number;
function guarded(a:string|number) {
  let yes:string|number='', no:string|number='', and:string|number='', or:string|number='';
  let predicate:string|number='', mixed:string|number='';
  typeof a === "string" ? yes=a : yes="fallback";
  typeof a === "number" ? no="fallback" : no=a;
  typeof a === "string" && (and=a);
  typeof a === "number" || (or=a);
  isNumber(a) || (predicate=a);
  typeof a === "number" && (mixed=a);
  const x:string=yes, y:string=no, z:string=and, w:string=or, p:string=predicate;
  const bad:string=mixed;
  const original:string=a;
  const wrong:number=or;
}`, [2322, 2322, 2322]);

  verify(`var first:number;
declare var first:number;
const n=first;
declare var second:string;
var second:string;
const t=second;
var ready:boolean = true;
declare var ready:boolean;
ready;
var initialized:number;
var initialized:number=1;
initialized;`, [2454]);

  verify(`function f(flag:boolean){ if(flag) return; else {var x=2;} x.toString(); }
function g(flag:boolean){ if(flag){var y=1;}else throw Error(); y.toString(); }
function h(flag:boolean){ if(flag){var z=1;} z.toString(); }
function i(flag:boolean){ if(flag) return; else {var val:number;} val.toString(); }`, [2454, 2454]);

  verify(`function test(flag:boolean) {
 var x:number;
 const f=()=>x;
 const g=function(){return x;};
 function h(){return x;}
 let y:string;
 const z=()=>y;
 let n:number; if(flag)n=1;
 const k=()=>n;
}
var globalValue:number;
const j=()=>globalValue;`, [2454]);

  verify(`function f(flag:boolean){
 let x:number;
 if(flag) x=1;
 const a=()=>x;
 let y:number;
 const b=()=>y;
 y=1;
 let z:number;
 function c(){ return z; }
}
`, [2454]);

  verify(`interface Dict { [s:string]:boolean }
declare let a:string,b:string;
const d0:Dict={[a]:""};
const d1:Dict={[a]:"",[b]:0};
const d2:Dict={[a]:"",[b]:true};
const d3:Dict={["foo"]:0,["bar"]:0};
const d4:Dict={a:0,b:0};
const d5:Dict={[""+"foo"]:0};
const d6:Dict={[""+"foo"]:0,[""+"bar"]:0};`, [2322, 2322, 2322, 2322, 2322, 2322, 2322, 2322, 2322]);

  verify(`interface Dict { [s:number]:boolean }
declare let a:number,b:number;
const d0:Dict={[a]:""};
const d1:Dict={[a]:"",[b]:0};
const d2:Dict={[a]:"",[b]:true};
const d3:Dict={[1]:0,[2]:0};
const d4:Dict={[+"a"]:""};
const d5:Dict={[+"a"]:"",[+"b"]:0};
const d6:Dict={[+"foo"]:0,[+"bar"]:0};
const d7:Dict={[+"foo"]:0,[+"bar"]:true};`, [2322, 2322, 2322, 2322, 2322, 2322, 2322, 2322, 2322]);

  verify(`interface Dict { [s:string]:boolean; known:boolean }
declare let a:string,b:string;
const d0:Dict={[a]:""};
const d1:Dict={[a]:"",[b]:0,known:true};
const d2:Dict={[a]:"",[b]:true,known:false};
const d3:Dict={known:true,[a]:0};
const d4:Dict={known:0,[a]:true};
const d5:Dict={known:0,[a]:0};
declare function put(d:Dict):void;
put({known:true,[a]:1});`, [2741, 2322, 2322, 2322, 2322, 2322, 2345]);

  verify(`declare const f:boolean;
let a:number;
f ? a=1 : a=2;
a;
let b:number;
f ? b=1:0;
b;
let c:number;
true && (c=1);
c;
let d:number;
false || (d=1);
d;`, [2454]);

  verify(`{
 let x:number;
 let y:number;
 ((x=1),(y=2)) && x;
 x; y;
}
{
 let v:number;
 true ? v=1 : 0;
 v;
}
`);

  verify(`const key="x"; const n=1;
declare const dyn:string;
const a:{x:string}={["x"]:1};
const b:{x:string}={[key]:1};
const c:{1:string}={[n]:1};
const d:{[k:number]:string}={[n]:1};
const f:{[k:string]:string}={[key]:1};
const g:{[k:string]:string}={[dyn]:1};
const h:{[k:string]:string}={["x"]:1};`, [2322, 2418, 2418, 2418, 2418, 2322, 2322]);

  verify(`interface Box<T> { value:T }
let b:Box;
b.value;
let c:Box<number,string>;
c.value;
let d:Missing;
d.value;
let e:Missing[];
e.length;
let f:Box<Missing>;
f.value;
declare var g:Missing;
g;`, [2314, 2314, 2304, 2304, 2454, 2304, 2454, 2304]);

  verify(`let x:number;
let y:string;
(x=1,y="abc") && y.length;
(x=1,y="abc") || x.toFixed();
x; y;
let a:number;
const t = (a=1) && a;
a;`);

  verify(`declare const cond:boolean;
let a:number;
let b:number;
let c:number;
cond && (a=1);
cond || (b=2);
cond ? c=1:c=2;
a;b;c;
let v:number;
const result=cond ? v=1:v=2;
v;`, [2454, 2454]);

  verify(`declare let ok:boolean;
function outer(){
  const local:number=3;
  {
    local;
    let local;
  }
  return local;
}
let held: number;
true || (held=1);
held;
let ready: string;
(ok ? ready="a": ready="b");
const bad:number=ready;`, [2448, 2454, 2322]);

  verify(`const key=Symbol();
declare let dyn:string;
const a:{[key]:string} = {[key]:123};
const b:{[s:string]:string}={[dyn]:true};
declare function accepts(d:{[s:string]:boolean}):void;
accepts({[dyn]:1});
const c:{[s:string]:boolean}={[dyn]:true};`, [2418, 2322, 2345]);

  verify(`const f = (flag:boolean) => {
 let x:number;
 let y:number;
 if(flag){ x=1; } else { x=2; }
 (y=x) && (x=3);
 const valid:number = x+y;
 return valid;
};`);

  verify(`interface Box<T>{value:T}
var first:Box<number>;
declare var first:Box<number>;
first.value;
declare var second:Box<number>;
var second:Box<number>;
second.value;
function shadow(){ const first={value:1}; first.value; }`, [2454]);

  verify(`declare const cond:boolean;
let val:string|number;
function set(){val="x"}
cond && set();
val;
let flag:boolean;
const result = cond ? (flag=true) : (flag=false);
flag;`, [2454]);

  verify(`const selfRef = selfRef;`, [7022, 2448]);

  verify(`const bool = {[true]:1}; const n = {[null]:1}; const big = {[1n]:1};`, [2464, 2464, 2464]);

  verify(`declare let key:string;
const ok = {[key]:true} satisfies {[key:string]:boolean};
const x = {[key]:123} satisfies {[key:string]:boolean};
const y:{[key:string]:boolean} = {[key]:123, ready:true};
const z:{[key:string]:boolean} = {[key]:123, ready:22};`, [1360, 2322, 2322]);
  console.log('Assignment flow, ambient variables and computed property diagnostics passed');
});
