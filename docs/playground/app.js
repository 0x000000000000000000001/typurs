function v(t=120){let o=Math.max(10,Math.min(600,Math.floor(t))),r=[`// Synthetic typurs benchmark (${o} typed records, mapped projections & checked functions)`,"export type ReadonlyProps<T> = { readonly [K in keyof T]: T[K] };","export type TagOf<T> = T extends { readonly kind: infer K } ? K : never;",""];for(let i=0;i<o;i++)r.push(`export interface Node${i} { readonly kind: "node_${i}"; id: number; weight: number; label: string; active: boolean; }`,`export type FrozenNode${i} = ReadonlyProps<Node${i}>;`,`export function scoreNode${i}(n: FrozenNode${i}): number { return n.active ? n.id + n.weight : n.weight; }`);r.push("");let a=Array.from({length:Math.min(o,32)},(i,c)=>`Node${c}`).join(" | ");return r.push(`export type SampleUnion = ${a};`,"export type SampleTag = TagOf<SampleUnion>;","","export function totalScore(items: readonly Node0[]): number {","  let sum = 0;","  for (const item of items) {","    sum += scoreNode0(item);","  }","  return sum;","}","","export const sample: number = totalScore([",'  { kind: "node_0", id: 1, weight: 40, label: "alpha", active: true },','  { kind: "node_0", id: 2, weight: 12, label: "beta", active: false },',"]);",""),r.join(`
`)}var u=[{id:"mapped-conditional",label:"Mapped & Conditional Types",description:"Key remapping, template literal keys, conditional infer, and mapped projections.",entry:"main.ts",expectErrors:!1,options:{declaration:!0,noUncheckedIndexedAccess:!1,noCheck:!1,noEmitOnError:!1},files:{"main.ts":`// Mapped types with key remapping, template literals, and conditional inference

type EventMap = {
  click: { x: number; y: number };
  resize: { width: number; height: number };
  close: void;
};

type Handlers<E> = {
  [K in keyof E as \`on\${Capitalize<string & K>}\`]: (payload: E[K]) => void;
};

type PayloadOf<T> = T extends (payload: infer P) => void ? P : never;

type ClickPayload = PayloadOf<Handlers<EventMap>["onClick"]>;

type PickByValue<T, V> = {
  [K in keyof T as T[K] extends V ? K : never]: T[K];
};

interface Metrics {
  service: string;
  parseMs: number;
  checkMs: number;
  emitMs: number;
  healthy: boolean;
}

type NumericMetrics = PickByValue<Metrics, number>;

export function sumMetrics(m: NumericMetrics): number {
  return m.parseMs + m.checkMs + m.emitMs;
}

export const handlers: Handlers<EventMap> = {
  onClick: (pos: ClickPayload) => {
    console.log(pos.x, pos.y);
  },
  onResize: ({ width, height }) => {
    console.log(width * height);
  },
  onClose: () => {},
};

export const totalMs = sumMetrics({ parseMs: 1.4, checkMs: 2.8, emitMs: 0.6 });
`}},{id:"generics-inference",label:"Generics & Inference",description:"Constrained generics, contextual typing, satisfies, and readonly tuples.",entry:"main.ts",expectErrors:!1,options:{declaration:!0,noUncheckedIndexedAccess:!1,noCheck:!1,noEmitOnError:!1},files:{"main.ts":`// Generic constraints, contextual callback inference, and satisfies

export interface Entry<K extends string, V> {
  readonly key: K;
  readonly value: V;
}

export function pluck<T, K extends keyof T>(items: readonly T[], key: K): T[K][] {
  return items.map(item => item[key]);
}

export function mapRecord<K extends string, A, B>(
  record: Record<K, A>,
  fn: (value: A, key: K) => B
): Record<K, B> {
  const out = {} as Record<K, B>;
  for (const key of Object.keys(record) as K[]) {
    out[key] = fn(record[key], key);
  }
  return out;
}

const compilers = [
  { name: "typurs", lang: "PureScript", native: true },
  { name: "tsgo", lang: "Go", native: true },
  { name: "tsc", lang: "TypeScript", native: false },
] as const;

export const names = pluck(compilers, "name");

export const palette = {
  ok: [52, 211, 153],
  warn: [251, 191, 36],
  err: [251, 113, 133],
} satisfies Record<string, readonly [number, number, number]>;

export const cssColors = mapRecord(palette, ([r, g, b]) => \`rgb(\${r}, \${g}, \${b})\`);
`}},{id:"narrowing-adt",label:"Narrowing & ADTs",description:"Discriminated unions, custom type predicates, and exhaustiveness checks.",entry:"main.ts",expectErrors:!1,options:{declaration:!0,noUncheckedIndexedAccess:!1,noCheck:!1,noEmitOnError:!1},files:{"main.ts":`// Algebraic data types, control-flow narrowing, and exhaustiveness checks

export type Expr =
  | { readonly tag: "lit"; readonly value: number }
  | { readonly tag: "neg"; readonly inner: Expr }
  | { readonly tag: "add"; readonly left: Expr; readonly right: Expr }
  | { readonly tag: "mul"; readonly left: Expr; readonly right: Expr };

function assertNever(value: never): never {
  throw new Error("Unexpected variant: " + String(value));
}

export function isLiteral(expr: Expr): expr is { readonly tag: "lit"; readonly value: number } {
  return expr.tag === "lit";
}

export function evaluate(expr: Expr): number {
  switch (expr.tag) {
    case "lit":
      return expr.value;
    case "neg":
      return -evaluate(expr.inner);
    case "add":
      return evaluate(expr.left) + evaluate(expr.right);
    case "mul":
      return evaluate(expr.left) * evaluate(expr.right);
    default:
      return assertNever(expr);
  }
}

export function describe(expr: Expr): string {
  if (isLiteral(expr)) {
    return \`lit(\${expr.value})\`;
  }
  return expr.tag;
}

const program: Expr = {
  tag: "mul",
  left: { tag: "add", left: { tag: "lit", value: 2 }, right: { tag: "lit", value: 5 } },
  right: { tag: "neg", inner: { tag: "lit", value: 6 } },
};

export const answer = evaluate(program);
export const summary = describe(program);
`}},{id:"type-errors",label:"Type Errors (Diagnostics)",description:"Intentional type errors showcasing line/column diagnostics and error codes.",entry:"main.ts",expectErrors:!0,options:{declaration:!1,noUncheckedIndexedAccess:!0,noCheck:!1,noEmitOnError:!1},files:{"main.ts":`// Intentional type errors: click any diagnostic to jump directly to its line

interface User {
  id: number;
  name: string;
  role: "admin" | "member";
}

function greet(user: User): string {
  return \`Hello, \${user.name} (\${user.role})\`;
}

// 1. Property type mismatch + invalid union literal
const alice: User = {
  id: "42",
  name: "Alice",
  role: "owner",
};

// 2. Missing required property 'role'
const bob: User = {
  id: 7,
  name: "Bob",
};

// 3. With --noUncheckedIndexedAccess, array reads include undefined
const scores: number[] = [10, 20, 30];
const firstScore: number = scores[0];

// 4. Return type mismatch
function double(n: number): number {
  return String(n * 2);
}

export const output = [greet(alice), greet(bob), firstScore, double(21)];
`}},{id:"multi-file",label:"Multi-File Project",description:"Three virtual modules with relative imports, shared types, and cross-file checking.",entry:"main.ts",expectErrors:!1,options:{declaration:!0,noUncheckedIndexedAccess:!1,noCheck:!1,noEmitOnError:!1},files:{"domain.ts":`export type Currency = "EUR" | "USD";

export interface LineItem {
  readonly sku: string;
  readonly unitCents: number;
  readonly qty: number;
}

export interface Invoice {
  readonly id: string;
  readonly currency: Currency;
  readonly items: readonly LineItem[];
}

export function subtotalCents(items: readonly LineItem[]): number {
  return items.reduce((sum, item) => sum + item.unitCents * item.qty, 0);
}

export function applyDiscount(cents: number, percent: number): number {
  const clamped = Math.max(0, Math.min(100, percent));
  return Math.round(cents * (1 - clamped / 100));
}
`,"format.ts":`import type { Currency, Invoice } from "./domain";
import { applyDiscount, subtotalCents } from "./domain";

export function formatMoney(cents: number, currency: Currency): string {
  const symbol = currency === "EUR" ? "EUR" : "USD";
  return \`\${(cents / 100).toFixed(2)} \${symbol}\`;
}

export function renderSummary(invoice: Invoice, discountPercent: number): string {
  const gross = subtotalCents(invoice.items);
  const net = applyDiscount(gross, discountPercent);
  return \`Invoice #\${invoice.id}: \${formatMoney(net, invoice.currency)} (before discount: \${formatMoney(gross, invoice.currency)})\`;
}
`,"main.ts":`import type { Invoice } from "./domain";
import { renderSummary } from "./format";

const invoice: Invoice = {
  id: "2026-0042",
  currency: "EUR",
  items: [
    { sku: "CORE-TS", unitCents: 4900, qty: 2 },
    { sku: "NATIVE-RS", unitCents: 12500, qty: 1 },
  ],
};

export const receipt: string = renderSummary(invoice, 15);
`}},{id:"synthetic-bench",label:"Synthetic Benchmark",description:"Generated multi-declaration module to observe live parse / check / emit timings.",entry:"bench.ts",expectErrors:!1,isBenchmark:!0,defaultBenchSize:120,options:{declaration:!1,noUncheckedIndexedAccess:!1,noCheck:!1,noEmitOnError:!1},files:{"bench.ts":v(120)}}];var s=(t)=>document.getElementById(t),e={presetSelect:s("presetSelect"),benchSizeWrap:s("benchSizeWrap"),benchSizeSelect:s("benchSizeSelect"),rerunBtn:s("rerunBtn"),targetSelect:s("targetSelect"),optDeclaration:s("optDeclaration"),optUncheckedIndex:s("optUncheckedIndex"),optNoCheck:s("optNoCheck"),optNoEmitOnError:s("optNoEmitOnError"),statusBadge:s("statusBadge"),engineDot:s("engineDot"),timeParse:s("timeParse"),timeCheck:s("timeCheck"),timeEmit:s("timeEmit"),timeTotal:s("timeTotal"),barParse:s("barParse"),barCheck:s("barCheck"),barEmit:s("barEmit"),fileTabs:s("fileTabs"),addFileBtn:s("addFileBtn"),resetBtn:s("resetBtn"),editorGutter:s("editorGutter"),codeHighlight:s("codeHighlight"),codeInput:s("codeInput"),presetDesc:s("presetDesc"),cursorPos:s("cursorPos"),diagTabCount:s("diagTabCount"),compactJsWrap:s("compactJsWrap"),optCompactJs:s("optCompactJs"),compactHint:s("compactHint"),copyOutputBtn:s("copyOutputBtn"),shareBtn:s("shareBtn"),viewJs:s("viewJs"),viewDts:s("viewDts"),viewDiagnostics:s("viewDiagnostics"),jsOutput:s("jsOutput"),dtsOutput:s("dtsOutput"),diagListFull:s("diagListFull"),diagDrawer:s("diagDrawer"),diagDrawerTitle:s("diagDrawerTitle"),diagListInline:s("diagListInline")},n={presetId:u[0].id,files:{...u[0].files},activeFile:u[0].entry,outputTab:"js",compactJs:!0,options:{target:"esnext",declaration:!0,noUncheckedIndexedAccess:!1,noCheck:!1,noEmitOnError:!1},lastResult:null,workerReady:!1,nextRequestId:1,latestRequestId:0,debounceTimer:null},C=new Worker(new URL("./worker.js",import.meta.url));C.onmessage=(t)=>{let o=t.data;if(!o)return;if(o.type==="ready"){n.workerReady=!0,e.engineDot.classList.remove("error"),e.engineDot.classList.add("ready"),d(0);return}if(o.id!==n.latestRequestId)return;if(o.type==="error"){g("err","Engine error"),e.engineDot.classList.remove("ready"),e.engineDot.classList.add("error"),e.jsOutput.textContent=o.error||"Unknown compiler error.";return}if(o.type==="result")n.lastResult=o,S(o)};C.onerror=(t)=>{e.engineDot.classList.remove("ready"),e.engineDot.classList.add("error"),g("err","Worker failed"),e.jsOutput.textContent=t.message||"Failed to load compiler worker."};function g(t,o){e.statusBadge.className=`status-badge status-${t}`,e.statusBadge.textContent=o}function d(t=120){if(n.debounceTimer)clearTimeout(n.debounceTimer);n.debounceTimer=setTimeout(w,t)}function w(){if(!n.workerReady)return;let t=n.nextRequestId++;n.latestRequestId=t,g("loading","Compiling..."),C.postMessage({id:t,type:"compile",payload:{files:{...n.files},entry:n.activeFile,options:{...n.options}}})}function y(t){return t.replaceAll("&","&amp;").replaceAll("<","&lt;").replaceAll(">","&gt;")}var O=/(\/\/[^\n]*|\/\*[\s\S]*?\*\/|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|`(?:\\.|[^`\\])*`|\b(?:export|import|from|type|interface|declare|function|const|let|var|return|if|else|switch|case|default|for|of|in|while|do|break|continue|try|catch|finally|new|throw|class|extends|implements|abstract|public|private|protected|override|static|get|set|enum|namespace|module|readonly|keyof|typeof|infer|is|as|satisfies|true|false|null|undefined|this|super|async|await|yield)\b|\b(?:string|number|boolean|void|never|unknown|any|bigint|symbol|object|Record|Array|ReadonlyArray|Promise|Partial|Required|Readonly|Pick|Omit|Extract|Exclude|NonNullable|ReturnType|Parameters|Capitalize|Uncapitalize|Uppercase|Lowercase|Map|Set|WeakMap|WeakSet|Error|Math|Object|String|Number|Boolean|JSON|RegExp|Date|Console)\b|\b[A-Z][A-Za-z0-9_]*\b|\b0[xXoObB][0-9a-fA-F_]+n?\b|\b\d+(?:\.\d+)?n?\b)/g,N=new Set(["export","import","from","type","interface","declare","function","const","let","var","return","if","else","switch","case","default","for","of","in","while","do","break","continue","try","catch","finally","new","throw","class","extends","implements","abstract","public","private","protected","override","static","get","set","enum","namespace","module","readonly","keyof","typeof","infer","is","as","satisfies","true","false","null","undefined","this","super","async","await","yield"]),A=new Set(["string","number","boolean","void","never","unknown","any","bigint","symbol","object","Record","Array","ReadonlyArray","Promise","Partial","Required","Readonly","Pick","Omit","Extract","Exclude","NonNullable","ReturnType","Parameters","Capitalize","Uncapitalize","Uppercase","Lowercase","Map","Set","WeakMap","WeakSet","Error","Math","Object","String","Number","Boolean","JSON","RegExp","Date","Console"]);function E(t){if(!t)return"";let o="",r=0;O.lastIndex=0;let a;while((a=O.exec(t))!==null){if(a.index>r)o+=y(t.slice(r,a.index));let i=a[0],c="";if(i.startsWith("//")||i.startsWith("/*"))c="tok-com";else if(i[0]==='"'||i[0]==="'"||i[0]==="`")c="tok-str";else if(N.has(i))c="tok-kw";else if(A.has(i))c="tok-ty";else if(i[0]>="A"&&i[0]<="Z")c="tok-id-ty";else c="tok-num";o+=`<span class="${c}">${y(i)}</span>`,r=a.index+i.length}if(r<t.length)o+=y(t.slice(r));return o}function h(){let t=e.codeInput.value,o=t.endsWith(`
`)?" ":`
`;e.codeHighlight.innerHTML=E(t)+o,x()}function x(){e.editorGutter.scrollTop=e.codeInput.scrollTop,e.codeHighlight.scrollTop=e.codeInput.scrollTop,e.codeHighlight.scrollLeft=e.codeInput.scrollLeft}function R(t){if(!t||!n.compactJs)return{text:t||"",collapsed:0};let o=t.split(`
`).length,r=t.replace(/\n(?:[ \t]*\n){2,}/g,`

`).replace(/^(?:[ \t]*\n)+/,""),a=r.split(`
`).length;return{text:r,collapsed:Math.max(0,o-a)}}function S(t){let{timingMs:o,diagnostics:r,outputs:a}=t,i=r.length;if(i===0)g("ok","OK · 0 errors");else g("err",`${i} ${i===1?"error":"errors"}`);e.timeParse.textContent=o.parse.toFixed(2),e.timeCheck.textContent=o.check.toFixed(2),e.timeEmit.textContent=o.emit.toFixed(2),e.timeTotal.textContent=o.total.toFixed(2);let c=Math.max(o.total,0.001);e.barParse.style.width=`${Math.min(100,o.parse/c*100)}%`,e.barCheck.style.width=`${Math.min(100,o.check/c*100)}%`,e.barEmit.style.width=`${Math.min(100,o.emit/c*100)}%`,e.diagTabCount.textContent=String(i),e.diagTabCount.classList.toggle("has-errors",i>0);let l=a[n.activeFile]??{js:t.js||"",dts:t.dts||"",canEmit:!0},p=R(l.js);if(p.collapsed>0)e.compactHint.textContent=`(-${p.collapsed})`,e.compactHint.classList.remove("hidden");else e.compactHint.textContent="",e.compactHint.classList.add("hidden");if(p.text)e.jsOutput.innerHTML=E(p.text);else if(n.activeFile.endsWith(".d.ts"))e.jsOutput.innerHTML='<span class="empty-note">// Declaration files (.d.ts) do not emit JavaScript.</span>';else if(n.options.noEmitOnError&&i>0)e.jsOutput.innerHTML='<span class="empty-note">// JavaScript emit skipped because --noEmitOnError is enabled and diagnostics were reported.</span>';else if(!l.canEmit)e.jsOutput.innerHTML='<span class="empty-note">// JavaScript emit skipped due to syntax or blocking errors.</span>';else e.jsOutput.innerHTML='<span class="empty-note">// Empty output.</span>';if(!n.options.declaration)e.dtsOutput.innerHTML='<span class="empty-note">// Enable the .d.ts option in the toolbar to generate declaration files.</span>';else if(l.dts)e.dtsOutput.innerHTML=E(l.dts);else if(n.options.noEmitOnError&&i>0)e.dtsOutput.innerHTML='<span class="empty-note">// Declaration emit skipped because --noEmitOnError is enabled.</span>';else e.dtsOutput.innerHTML='<span class="empty-note">// No declaration output for this file.</span>';P(r),b(),m()}function M(t){let o=document.createElement("li");return o.className="diag-item",o.innerHTML=`
    <div class="diag-meta">
      <span class="diag-loc">${y(t.file||n.activeFile)}(${t.line},${t.column})</span>
      ${t.code?`<span class="diag-code">TS${t.code}</span>`:""}
    </div>
    <div class="diag-msg">${y(t.message)}</div>
  `,o.addEventListener("click",()=>j(t.file||n.activeFile,t.line,t.column)),o}function P(t){if(e.diagListFull.innerHTML="",e.diagListInline.innerHTML="",t.length===0){let r=document.createElement("li");r.className="diag-empty",r.textContent="No type or syntax errors.",e.diagListFull.appendChild(r),e.diagDrawer.classList.add("hidden");return}for(let r of t)e.diagListFull.appendChild(M(r)),e.diagListInline.appendChild(M(r));e.diagDrawerTitle.textContent=`${t.length} ${t.length===1?"Diagnostic":"Diagnostics"}`;let o=n.outputTab!=="diagnostics";e.diagDrawer.classList.toggle("hidden",!o)}function j(t,o,r){if(t&&Object.prototype.hasOwnProperty.call(n.files,t)&&t!==n.activeFile)T(t);let i=e.codeInput.value.split(`
`),c=Math.max(1,Math.min(i.length,o)),l=0;for(let k=0;k<c-1;k++)l+=i[k].length+1;let p=Math.max(0,Math.min(i[c-1].length,r-1)),I=l+p;e.codeInput.focus(),e.codeInput.setSelectionRange(I,I);let D=20,F=Math.max(0,(c-4)*D);e.codeInput.scrollTop=F,x(),f()}function m(){let o=e.codeInput.value.split(`
`).length,r=new Set;if(n.lastResult&&Array.isArray(n.lastResult.diagnostics)){for(let i of n.lastResult.diagnostics)if((i.file||n.activeFile)===n.activeFile)r.add(i.line)}let a="";for(let i=1;i<=o;i++)a+=`<div class="gutter-line${r.has(i)?" has-error":""}">${i}</div>`;e.editorGutter.innerHTML=a,x()}function b(){let t=Object.keys(n.files),o=new Map;if(n.lastResult&&Array.isArray(n.lastResult.diagnostics))for(let r of n.lastResult.diagnostics){let a=r.file||n.activeFile;o.set(a,(o.get(a)??0)+1)}e.fileTabs.innerHTML="";for(let r of t){let a=document.createElement("button");a.type="button",a.className=`file-tab${r===n.activeFile?" active":""}`,a.setAttribute("role","tab"),a.setAttribute("aria-selected",String(r===n.activeFile));let i=document.createElement("span");i.textContent=r,a.appendChild(i);let c=o.get(r)??0;if(c>0){let l=document.createElement("span");l.className="tab-err-dot",l.textContent=String(c),a.appendChild(l)}if(t.length>1){let l=document.createElement("span");l.className="tab-close",l.textContent="×",l.title=`Remove ${r}`,l.addEventListener("click",(p)=>{p.stopPropagation(),U(r)}),a.appendChild(l)}a.addEventListener("click",()=>T(r)),e.fileTabs.appendChild(a)}}function T(t){if(!Object.prototype.hasOwnProperty.call(n.files,t))return;if(n.activeFile=t,e.codeInput.value=n.files[t],e.codeInput.scrollTop=0,e.codeInput.scrollLeft=0,b(),h(),m(),f(),n.lastResult)S(n.lastResult)}function U(t){if(Object.keys(n.files).length<=1)return;if(delete n.files[t],n.activeFile===t)n.activeFile=Object.keys(n.files)[0],e.codeInput.value=n.files[n.activeFile],h();b(),m(),d(0)}function H(){let t=window.prompt("New virtual file name (for example: utils.ts or env.d.ts):","utils.ts");if(!t)return;let o=t.trim().replace(/^\/+/,"");if(!o)return;if(!/\.(?:[cm]?ts)$/i.test(o))o+=".ts";if(!Object.prototype.hasOwnProperty.call(n.files,o))n.files[o]=`export const helper = (x: number): number => x * 2;
`;T(o),d(0)}function f(){let t=e.codeInput.selectionStart??0,r=e.codeInput.value.slice(0,t).split(`
`),a=r.length,i=r[r.length-1].length+1;e.cursorPos.textContent=`Ln ${a}, Col ${i}`}function B(){e.targetSelect.value=n.options.target,e.optDeclaration.checked=Boolean(n.options.declaration),e.optUncheckedIndex.checked=Boolean(n.options.noUncheckedIndexedAccess),e.optNoCheck.checked=Boolean(n.options.noCheck),e.optNoEmitOnError.checked=Boolean(n.options.noEmitOnError)}function L(t){let o=u.find((r)=>r.id===t)??u[0];if(n.presetId=o.id,e.presetSelect.value=o.id,e.presetDesc.textContent=o.description,e.benchSizeWrap.classList.toggle("hidden",!o.isBenchmark),o.isBenchmark){let r=Number(e.benchSizeSelect.value||o.defaultBenchSize||120);n.files={[o.entry]:v(r)}}else n.files={...o.files};n.activeFile=o.entry,n.options={target:"esnext",declaration:Boolean(o.options?.declaration),noUncheckedIndexedAccess:Boolean(o.options?.noUncheckedIndexedAccess),noCheck:Boolean(o.options?.noCheck),noEmitOnError:Boolean(o.options?.noEmitOnError)},B(),e.codeInput.value=n.files[n.activeFile],e.codeInput.scrollTop=0,e.codeInput.scrollLeft=0,b(),h(),m(),f(),d(0)}function K(t){if(n.outputTab=t,document.querySelectorAll(".out-tab").forEach((o)=>{let r=o.dataset.tab===t;o.classList.toggle("active",r),o.setAttribute("aria-selected",String(r))}),e.viewJs.classList.toggle("hidden",t!=="js"),e.viewDts.classList.toggle("hidden",t!=="dts"),e.viewDiagnostics.classList.toggle("hidden",t!=="diagnostics"),e.compactJsWrap.classList.toggle("hidden",t!=="js"),n.lastResult){let o=t!=="diagnostics"&&n.lastResult.diagnostics.length>0;e.diagDrawer.classList.toggle("hidden",!o)}}function z(){let t=JSON.stringify({entry:n.activeFile,files:n.files,options:n.options}),o=new TextEncoder().encode(t),r="";for(let a=0;a<o.length;a++)r+=String.fromCharCode(o[a]);return btoa(r).replaceAll("+","-").replaceAll("/","_").replace(/=+$/,"")}function J(){let t=window.location.hash||"";if(!t.startsWith("#code="))return!1;try{let o=t.slice(6).replaceAll("-","+").replaceAll("_","/"),r=atob(o),a=new Uint8Array(r.length);for(let c=0;c<r.length;c++)a[c]=r.charCodeAt(c);let i=JSON.parse(new TextDecoder().decode(a));if(!i||typeof i.files!=="object"||Object.keys(i.files).length===0)return!1;return n.files=i.files,n.activeFile=i.entry&&i.files[i.entry]?i.entry:Object.keys(i.files)[0],n.options={...n.options,...i.options||{}},B(),e.presetDesc.textContent="Loaded from shared link.",e.codeInput.value=n.files[n.activeFile],b(),h(),m(),f(),!0}catch{return!1}}for(let t of u){let o=document.createElement("option");o.value=t.id,o.textContent=t.label,e.presetSelect.appendChild(o)}e.presetSelect.addEventListener("change",()=>{history.replaceState(null,"",window.location.pathname+window.location.search),L(e.presetSelect.value)});e.benchSizeSelect.addEventListener("change",()=>{let t=Number(e.benchSizeSelect.value||120);n.files[n.activeFile]=v(t),e.codeInput.value=n.files[n.activeFile],h(),m(),d(0)});e.rerunBtn.addEventListener("click",()=>w());e.addFileBtn.addEventListener("click",H);e.resetBtn.addEventListener("click",()=>L(n.presetId));e.targetSelect.addEventListener("change",()=>{n.options.target=e.targetSelect.value,d(0)});e.optDeclaration.addEventListener("change",()=>{n.options.declaration=e.optDeclaration.checked,d(0)});e.optUncheckedIndex.addEventListener("change",()=>{n.options.noUncheckedIndexedAccess=e.optUncheckedIndex.checked,d(0)});e.optNoCheck.addEventListener("change",()=>{n.options.noCheck=e.optNoCheck.checked,d(0)});e.optNoEmitOnError.addEventListener("change",()=>{n.options.noEmitOnError=e.optNoEmitOnError.checked,d(0)});e.optCompactJs.addEventListener("change",()=>{if(n.compactJs=e.optCompactJs.checked,n.lastResult)S(n.lastResult)});e.codeInput.addEventListener("input",()=>{n.files[n.activeFile]=e.codeInput.value,h(),m(),f(),d(120)});e.codeInput.addEventListener("scroll",x);e.codeInput.addEventListener("click",f);e.codeInput.addEventListener("keyup",f);e.codeInput.addEventListener("keydown",(t)=>{if((t.metaKey||t.ctrlKey)&&t.key==="Enter"){t.preventDefault(),w();return}if(t.key==="Tab"){t.preventDefault();let o=e.codeInput.selectionStart,r=e.codeInput.selectionEnd,a=e.codeInput.value;e.codeInput.value=a.slice(0,o)+"  "+a.slice(r),e.codeInput.selectionStart=e.codeInput.selectionEnd=o+2,n.files[n.activeFile]=e.codeInput.value,h(),m(),f(),d(120)}});document.querySelectorAll(".out-tab").forEach((t)=>{t.addEventListener("click",()=>K(t.dataset.tab))});e.copyOutputBtn.addEventListener("click",async()=>{if(!n.lastResult)return;let t=n.lastResult.outputs[n.activeFile]??n.lastResult,o="";if(n.outputTab==="js")o=R(t.js||"").text;else if(n.outputTab==="dts")o=t.dts||"";else o=n.lastResult.diagnostics.map((r)=>r.raw).join(`
`);try{await navigator.clipboard.writeText(o);let r=e.copyOutputBtn.textContent;e.copyOutputBtn.textContent="Copied",setTimeout(()=>{e.copyOutputBtn.textContent=r},1200)}catch{}});e.shareBtn.addEventListener("click",async()=>{let t="#code="+z();history.replaceState(null,"",t);try{await navigator.clipboard.writeText(window.location.href);let o=e.shareBtn.textContent;e.shareBtn.textContent="Link copied",setTimeout(()=>{e.shareBtn.textContent=o},1400)}catch{}});if(!J())L(u[0].id);
