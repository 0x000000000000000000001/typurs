import assert from 'node:assert/strict';
import { mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check } from '../tools/reference.mjs';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-web-context-'));
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext', '--target', 'esnext',
  '--skipLibCheck', '--moduleDetection', 'force', '--noEmit'];
function verify(source, codes = []) {
  writeFileSync(join(cwd, 'use.ts'), source);
  const run = path => check({ path, args }, cwd, 'use.ts').result;
  const actual = run(cli);
  if (reference) assert.deepEqual(actual, run(reference), source);
  assert.equal(actual.status, codes.length ? 2 : 0, JSON.stringify(actual));
  assert.deepEqual(actual.diagnostics.map(d => Number(d.split(' TS')[1])).sort(), codes.toSorted(), source);
}

try {
  verify(`declare function q<E extends Element = Element>(s: string): E|null;
let a:HTMLDivElement = q('a')!;
let b:HTMLDivElement|null = q('b');
const c = q<HTMLDivElement>('c')!;
const d: HTMLDivElement = q('b');`, [2322]);

  verify(`let rect:SVGRectElement = document.querySelector('.rect')!;
let el:HTMLDivElement = document.querySelector('div')!;
let bad:HTMLDivElement = document.querySelector('button')!;
document.querySelector<number>('x');`, [2741, 2344]);

  verify(`let rect:SVGRectElement = document.querySelector('.rect')!;
const w:number = rect.width.baseVal.value;
const r: SVGCircleElement = window.document.querySelector('circle')!;
const d: HTMLDivElement = document.querySelector('div')!;
const f: Element|null = document.querySelector("#root");`);

  verify(`declare const e: MessageEvent<string>;
const s:string=e.data;
const n:number=e.data;
e.origin='x';
const opts: AddEventListenerOptions={capture:true,once:true};
const bad: EventListenerOptions={capture:42};
declare const a: WindowEventMap['message'];
const b:number=a.origin;
const c: WindowEventMap['load']=a;
const x:EventListenerObject={handleEvent(e){e.preventDefault()}};
const z:EventListener=(e)=>{e.bubbles; e.bad;};`, [2322, 2540, 2322, 2322, 2339]);

  verify(`const rect = document.querySelector<SVGRectElement>('rect');
rect.width;
const svg:SVGRectElement = document.querySelector('.rect');
document.querySelector(123);
declare const el:Element;
const tag:string=el.querySelector('button')!.type;`, [18047, 2322, 2769]);

  verify(`interface Events { ping: string; ready: number }
type Generic = <K extends keyof Events>(name:K, cb:(x:Events[K])=>void)=>void;
type Bad = (name:"ping", cb:(x:number)=>void)=>void;
declare const single:Generic;
const wrong:Bad = single;
type Multiple = {<K extends keyof Events>(name:K, cb:(x:Events[K])=>void):void; (name:"end", cb:(x:boolean)=>void):void };
declare const many:Multiple;
const multi:Bad = many;
type Requests = { (name:"ping",cb:(x:number)=>void):void; (name:"ready",cb:(x:number)=>void):void };
const reqs: Requests = many;
const more: Requests = single;`, [2322]);

  verify(`interface Events { ping: string; ready: number }
type Multiple = {<K extends keyof Events>(name:K, cb:(x:Events[K])=>void):number; (name:"end", cb:(x:boolean)=>void):number };
declare const many:Multiple;
type Requests = { (name:"ping",cb:(x:number)=>void):string; (name:"ready",cb:(x:number)=>void):number };
const wrong:Requests=many;
declare const specific: { (name:"ping", cb:(x:string)=>void):string; (name:"ready", cb:(x:number)=>void):number };
const wrong2:Requests=specific;`, [2322, 2322]);

  verify(`const document = { querySelector(s:string) { return s.length; } };
interface SVGRectElement { local: boolean }
interface WindowEventMap { input: number }
const good: number = document.querySelector("rect")!;
const bad: string = document.querySelector("rect")!;
declare const view:SVGRectElement;
view.local;
view.width;
const input:WindowEventMap["input"]=1;
const native: Element | null=window.document.querySelector(".real");`, [2322, 2339]);

  verify(`declare const map:WindowEventMap;
const event: MessageEvent = map.message;
const origin:string = event.origin;
const listener: EventListenerOrEventListenerObject = { handleEvent(e:Event) { e.preventDefault(); } };
const opts: AddEventListenerOptions = {once:true, passive:false};`);

  verify(`declare const cond:boolean;
let x:number|string|boolean=0;
while(cond){ if(typeof x === "number") x="abc"; else x=x.slice(); }`);

  verify(`declare const cond:boolean;
let x:number|string|boolean=0;
while(cond){ if(typeof x === "number") x="abc"; else x=x.slice(); x = true; }`, [2339]);

  verify(`declare let cond:boolean;
let x:number|string|boolean=0;
declare const another:boolean;
while(cond){ if(typeof x==="number") x="abc"; else x=x.slice(); cond ? x = another : x; }`, [2339]);

  verify(`let x:number|string|boolean=0;
declare const cond:boolean;
while((x=true) && cond){ if(typeof x==="number") x="abc"; else x=x.slice(); }`, [2339]);

  verify(`declare let cond:boolean;
let x:number|string|boolean=0;
let y:0|1=0;
while(cond){ if(typeof x==="number") x="abc"; else x=x.slice(); if(y===1) x=true; y=1; }`, [2339]);

  verify(`declare let cond:boolean;
let x:number|string|boolean=0;
let y:0|1=0;
declare const other:boolean;
while(cond){ if(typeof x==="number") x="abc"; else x=x.slice(); if(y===1) x=other; y=1; }`, [2339]);

  verify(`declare let cond:boolean;
let x:number|string|boolean=0;
declare const other:boolean;
while((x=other,cond)){ if(typeof x==="number") x="abc"; else x=x.slice(); }`, [2339]);
  console.log('DOM signatures, contextual calls and overloaded callbacks passed');
} finally {
  rmSync(cwd, { recursive: true, force: true });
}
