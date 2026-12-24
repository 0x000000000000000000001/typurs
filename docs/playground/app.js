function g(t=120){let r=Math.max(10,Math.min(600,Math.floor(t))),o=[`// Synthetic typurs benchmark (${r} typed records, mapped projections & checked functions)`,"export type ReadonlyProps<T> = { readonly [K in keyof T]: T[K] };","export type TagOf<T> = T extends { readonly kind: infer K } ? K : never;",""];for(let i=0;i<r;i++)o.push(`export interface Node${i} { readonly kind: "node_${i}"; id: number; weight: number; label: string; active: boolean; }`,`export type FrozenNode${i} = ReadonlyProps<Node${i}>;`,`export function scoreNode${i}(n: FrozenNode${i}): number { return n.active ? n.id + n.weight : n.weight; }`);o.push("");let s=Array.from({length:Math.min(r,32)},(i,c)=>`Node${c}`).join(" | ");return o.push(`export type SampleUnion = ${s};`,"export type SampleTag = TagOf<SampleUnion>;","","export function totalScore(items: readonly Node0[]): number {","  let sum = 0;","  for (const item of items) {","    sum += scoreNode0(item);","  }","  return sum;","}","","export const sample: number = totalScore([",'  { kind: "node_0", id: 1, weight: 40, label: "alpha", active: true },','  { kind: "node_0", id: 2, weight: 12, label: "beta", active: false },',"]);",""),o.join(`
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
`}},{id:"synthetic-bench",label:"Synthetic Benchmark",description:"Generated multi-declaration module to observe live parse / check / emit timings.",entry:"bench.ts",expectErrors:!1,isBenchmark:!0,defaultBenchSize:120,options:{declaration:!1,noUncheckedIndexedAccess:!1,noCheck:!1,noEmitOnError:!1},files:{"bench.ts":g(120)}}];var a=(t)=>document.getElementById(t),e={presetSelect:a("presetSelect"),benchSizeWrap:a("benchSizeWrap"),benchSizeSelect:a("benchSizeSelect"),rerunBtn:a("rerunBtn"),targetSelect:a("targetSelect"),optDeclaration:a("optDeclaration"),optUncheckedIndex:a("optUncheckedIndex"),optNoCheck:a("optNoCheck"),optNoEmitOnError:a("optNoEmitOnError"),statusBadge:a("statusBadge"),engineDot:a("engineDot"),timeParse:a("timeParse"),timeCheck:a("timeCheck"),timeEmit:a("timeEmit"),timeTotal:a("timeTotal"),barParse:a("barParse"),barCheck:a("barCheck"),barEmit:a("barEmit"),fileTabs:a("fileTabs"),addFileBtn:a("addFileBtn"),resetBtn:a("resetBtn"),editorGutter:a("editorGutter"),codeInput:a("codeInput"),presetDesc:a("presetDesc"),cursorPos:a("cursorPos"),diagTabCount:a("diagTabCount"),copyOutputBtn:a("copyOutputBtn"),shareBtn:a("shareBtn"),viewJs:a("viewJs"),viewDts:a("viewDts"),viewDiagnostics:a("viewDiagnostics"),jsOutput:a("jsOutput"),dtsOutput:a("dtsOutput"),diagListFull:a("diagListFull"),diagDrawer:a("diagDrawer"),diagDrawerTitle:a("diagDrawerTitle"),diagListInline:a("diagListInline")},n={presetId:u[0].id,files:{...u[0].files},activeFile:u[0].entry,outputTab:"js",options:{target:"esnext",declaration:!0,noUncheckedIndexedAccess:!1,noCheck:!1,noEmitOnError:!1},lastResult:null,workerReady:!1,nextRequestId:1,latestRequestId:0,debounceTimer:null},x=new Worker(new URL("./worker.js",import.meta.url));x.onmessage=(t)=>{let r=t.data;if(!r)return;if(r.type==="ready"){n.workerReady=!0,e.engineDot.classList.remove("error"),e.engineDot.classList.add("ready"),d(0);return}if(r.id!==n.latestRequestId)return;if(r.type==="error"){h("err","Engine error"),e.engineDot.classList.remove("ready"),e.engineDot.classList.add("error"),e.jsOutput.textContent=r.error||"Unknown compiler error.";return}if(r.type==="result")n.lastResult=r,O(r)};x.onerror=(t)=>{e.engineDot.classList.remove("ready"),e.engineDot.classList.add("error"),h("err","Worker failed"),e.jsOutput.textContent=t.message||"Failed to load compiler worker."};function h(t,r){e.statusBadge.className=`status-badge status-${t}`,e.statusBadge.textContent=r}function d(t=120){if(n.debounceTimer)clearTimeout(n.debounceTimer);n.debounceTimer=setTimeout(k,t)}function k(){if(!n.workerReady)return;let t=n.nextRequestId++;n.latestRequestId=t,h("loading","Compiling..."),x.postMessage({id:t,type:"compile",payload:{files:{...n.files},entry:n.activeFile,options:{...n.options}}})}function f(t){return t.replaceAll("&","&amp;").replaceAll("<","&lt;").replaceAll(">","&gt;")}var S=/(\/\/[^\n]*|\/\*[\s\S]*?\*\/|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|`(?:\\.|[^`\\])*`|\b(?:export|import|from|type|interface|declare|function|const|let|var|return|if|else|switch|case|default|for|of|in|while|new|throw|class|extends|implements|readonly|as|satisfies|true|false|null|undefined|async|await)\b|\b(?:string|number|boolean|void|never|unknown|any|bigint|symbol|object|Record|Array|ReadonlyArray|Promise)\b|\b\d+(?:\.\d+)?\b)/g,B=new Set(["export","import","from","type","interface","declare","function","const","let","var","return","if","else","switch","case","default","for","of","in","while","new","throw","class","extends","implements","readonly","as","satisfies","true","false","null","undefined","async","await"]),D=new Set(["string","number","boolean","void","never","unknown","any","bigint","symbol","object","Record","Array","ReadonlyArray","Promise"]);function I(t){if(!t)return"";let r="",o=0;S.lastIndex=0;let s;while((s=S.exec(t))!==null){if(s.index>o)r+=f(t.slice(o,s.index));let i=s[0],c="";if(i.startsWith("//")||i.startsWith("/*"))c="tok-com";else if(i[0]==='"'||i[0]==="'"||i[0]==="`")c="tok-str";else if(B.has(i))c="tok-kw";else if(D.has(i))c="tok-ty";else c="tok-num";r+=`<span class="${c}">${f(i)}</span>`,o=s.index+i.length}if(o<t.length)r+=f(t.slice(o));return r}function O(t){let{timingMs:r,diagnostics:o,outputs:s}=t,i=o.length;if(i===0)h("ok","OK · 0 errors");else h("err",`${i} ${i===1?"error":"errors"}`);e.timeParse.textContent=r.parse.toFixed(2),e.timeCheck.textContent=r.check.toFixed(2),e.timeEmit.textContent=r.emit.toFixed(2),e.timeTotal.textContent=r.total.toFixed(2);let c=Math.max(r.total,0.001);e.barParse.style.width=`${Math.min(100,r.parse/c*100)}%`,e.barCheck.style.width=`${Math.min(100,r.check/c*100)}%`,e.barEmit.style.width=`${Math.min(100,r.emit/c*100)}%`,e.diagTabCount.textContent=String(i),e.diagTabCount.classList.toggle("has-errors",i>0);let l=s[n.activeFile]??{js:t.js||"",dts:t.dts||"",canEmit:!0};if(l.js)e.jsOutput.innerHTML=I(l.js);else if(n.activeFile.endsWith(".d.ts"))e.jsOutput.innerHTML='<span class="empty-note">// Declaration files (.d.ts) do not emit JavaScript.</span>';else if(n.options.noEmitOnError&&i>0)e.jsOutput.innerHTML='<span class="empty-note">// JavaScript emit skipped because --noEmitOnError is enabled and diagnostics were reported.</span>';else if(!l.canEmit)e.jsOutput.innerHTML='<span class="empty-note">// JavaScript emit skipped due to syntax or blocking errors.</span>';else e.jsOutput.innerHTML='<span class="empty-note">// Empty output.</span>';if(!n.options.declaration)e.dtsOutput.innerHTML='<span class="empty-note">// Enable the .d.ts option in the toolbar to generate declaration files.</span>';else if(l.dts)e.dtsOutput.innerHTML=I(l.dts);else if(n.options.noEmitOnError&&i>0)e.dtsOutput.innerHTML='<span class="empty-note">// Declaration emit skipped because --noEmitOnError is enabled.</span>';else e.dtsOutput.innerHTML='<span class="empty-note">// No declaration output for this file.</span>';F(o),y(),p()}function L(t){let r=document.createElement("li");return r.className="diag-item",r.innerHTML=`
    <div class="diag-meta">
      <span class="diag-loc">${f(t.file||n.activeFile)}(${t.line},${t.column})</span>
      ${t.code?`<span class="diag-code">TS${t.code}</span>`:""}
    </div>
    <div class="diag-msg">${f(t.message)}</div>
  `,r.addEventListener("click",()=>A(t.file||n.activeFile,t.line,t.column)),r}function F(t){if(e.diagListFull.innerHTML="",e.diagListInline.innerHTML="",t.length===0){let o=document.createElement("li");o.className="diag-empty",o.textContent="No type or syntax errors.",e.diagListFull.appendChild(o),e.diagDrawer.classList.add("hidden");return}for(let o of t)e.diagListFull.appendChild(L(o)),e.diagListInline.appendChild(L(o));e.diagDrawerTitle.textContent=`${t.length} ${t.length===1?"Diagnostic":"Diagnostics"}`;let r=n.outputTab!=="diagnostics";e.diagDrawer.classList.toggle("hidden",!r)}function A(t,r,o){if(t&&Object.prototype.hasOwnProperty.call(n.files,t)&&t!==n.activeFile)E(t);let i=e.codeInput.value.split(`
`),c=Math.max(1,Math.min(i.length,r)),l=0;for(let v=0;v<c-1;v++)l+=i[v].length+1;let b=Math.max(0,Math.min(i[c-1].length,o-1)),C=l+b;e.codeInput.focus(),e.codeInput.setSelectionRange(C,C);let R=20.15,T=Math.max(0,(c-4)*R);e.codeInput.scrollTop=T,e.editorGutter.scrollTop=T,m()}function p(){let r=e.codeInput.value.split(`
`).length,o=new Set;if(n.lastResult&&Array.isArray(n.lastResult.diagnostics)){for(let i of n.lastResult.diagnostics)if((i.file||n.activeFile)===n.activeFile)o.add(i.line)}let s="";for(let i=1;i<=r;i++)s+=`<div class="gutter-line${o.has(i)?" has-error":""}">${i}</div>`;e.editorGutter.innerHTML=s,e.editorGutter.scrollTop=e.codeInput.scrollTop}function y(){let t=Object.keys(n.files),r=new Map;if(n.lastResult&&Array.isArray(n.lastResult.diagnostics))for(let o of n.lastResult.diagnostics){let s=o.file||n.activeFile;r.set(s,(r.get(s)??0)+1)}e.fileTabs.innerHTML="";for(let o of t){let s=document.createElement("button");s.type="button",s.className=`file-tab${o===n.activeFile?" active":""}`,s.setAttribute("role","tab"),s.setAttribute("aria-selected",String(o===n.activeFile));let i=document.createElement("span");i.textContent=o,s.appendChild(i);let c=r.get(o)??0;if(c>0){let l=document.createElement("span");l.className="tab-err-dot",l.textContent=String(c),s.appendChild(l)}if(t.length>1){let l=document.createElement("span");l.className="tab-close",l.textContent="×",l.title=`Remove ${o}`,l.addEventListener("click",(b)=>{b.stopPropagation(),N(o)}),s.appendChild(l)}s.addEventListener("click",()=>E(o)),e.fileTabs.appendChild(s)}}function E(t){if(!Object.prototype.hasOwnProperty.call(n.files,t))return;if(n.activeFile=t,e.codeInput.value=n.files[t],e.codeInput.scrollTop=0,y(),p(),m(),n.lastResult)O(n.lastResult)}function N(t){if(Object.keys(n.files).length<=1)return;if(delete n.files[t],n.activeFile===t)n.activeFile=Object.keys(n.files)[0],e.codeInput.value=n.files[n.activeFile];y(),p(),d(0)}function j(){let t=window.prompt("New virtual file name (for example: utils.ts or env.d.ts):","utils.ts");if(!t)return;let r=t.trim().replace(/^\/+/,"");if(!r)return;if(!/\.(?:[cm]?ts)$/i.test(r))r+=".ts";if(!Object.prototype.hasOwnProperty.call(n.files,r))n.files[r]=`export const helper = (x: number): number => x * 2;
`;E(r),d(0)}function m(){let t=e.codeInput.selectionStart??0,o=e.codeInput.value.slice(0,t).split(`
`),s=o.length,i=o[o.length-1].length+1;e.cursorPos.textContent=`Ln ${s}, Col ${i}`}function M(){e.targetSelect.value=n.options.target,e.optDeclaration.checked=Boolean(n.options.declaration),e.optUncheckedIndex.checked=Boolean(n.options.noUncheckedIndexedAccess),e.optNoCheck.checked=Boolean(n.options.noCheck),e.optNoEmitOnError.checked=Boolean(n.options.noEmitOnError)}function w(t){let r=u.find((o)=>o.id===t)??u[0];if(n.presetId=r.id,e.presetSelect.value=r.id,e.presetDesc.textContent=r.description,e.benchSizeWrap.classList.toggle("hidden",!r.isBenchmark),r.isBenchmark){let o=Number(e.benchSizeSelect.value||r.defaultBenchSize||120);n.files={[r.entry]:g(o)}}else n.files={...r.files};n.activeFile=r.entry,n.options={target:"esnext",declaration:Boolean(r.options?.declaration),noUncheckedIndexedAccess:Boolean(r.options?.noUncheckedIndexedAccess),noCheck:Boolean(r.options?.noCheck),noEmitOnError:Boolean(r.options?.noEmitOnError)},M(),e.codeInput.value=n.files[n.activeFile],e.codeInput.scrollTop=0,y(),p(),m(),d(0)}function P(t){if(n.outputTab=t,document.querySelectorAll(".out-tab").forEach((r)=>{let o=r.dataset.tab===t;r.classList.toggle("active",o),r.setAttribute("aria-selected",String(o))}),e.viewJs.classList.toggle("hidden",t!=="js"),e.viewDts.classList.toggle("hidden",t!=="dts"),e.viewDiagnostics.classList.toggle("hidden",t!=="diagnostics"),n.lastResult){let r=t!=="diagnostics"&&n.lastResult.diagnostics.length>0;e.diagDrawer.classList.toggle("hidden",!r)}}function U(){let t=JSON.stringify({entry:n.activeFile,files:n.files,options:n.options}),r=new TextEncoder().encode(t),o="";for(let s=0;s<r.length;s++)o+=String.fromCharCode(r[s]);return btoa(o).replaceAll("+","-").replaceAll("/","_").replace(/=+$/,"")}function K(){let t=window.location.hash||"";if(!t.startsWith("#code="))return!1;try{let r=t.slice(6).replaceAll("-","+").replaceAll("_","/"),o=atob(r),s=new Uint8Array(o.length);for(let c=0;c<o.length;c++)s[c]=o.charCodeAt(c);let i=JSON.parse(new TextDecoder().decode(s));if(!i||typeof i.files!=="object"||Object.keys(i.files).length===0)return!1;return n.files=i.files,n.activeFile=i.entry&&i.files[i.entry]?i.entry:Object.keys(i.files)[0],n.options={...n.options,...i.options||{}},M(),e.presetDesc.textContent="Loaded from shared link.",e.codeInput.value=n.files[n.activeFile],y(),p(),m(),!0}catch{return!1}}for(let t of u){let r=document.createElement("option");r.value=t.id,r.textContent=t.label,e.presetSelect.appendChild(r)}e.presetSelect.addEventListener("change",()=>{history.replaceState(null,"",window.location.pathname+window.location.search),w(e.presetSelect.value)});e.benchSizeSelect.addEventListener("change",()=>{let t=Number(e.benchSizeSelect.value||120);n.files[n.activeFile]=g(t),e.codeInput.value=n.files[n.activeFile],p(),d(0)});e.rerunBtn.addEventListener("click",()=>k());e.addFileBtn.addEventListener("click",j);e.resetBtn.addEventListener("click",()=>w(n.presetId));e.targetSelect.addEventListener("change",()=>{n.options.target=e.targetSelect.value,d(0)});e.optDeclaration.addEventListener("change",()=>{n.options.declaration=e.optDeclaration.checked,d(0)});e.optUncheckedIndex.addEventListener("change",()=>{n.options.noUncheckedIndexedAccess=e.optUncheckedIndex.checked,d(0)});e.optNoCheck.addEventListener("change",()=>{n.options.noCheck=e.optNoCheck.checked,d(0)});e.optNoEmitOnError.addEventListener("change",()=>{n.options.noEmitOnError=e.optNoEmitOnError.checked,d(0)});e.codeInput.addEventListener("input",()=>{n.files[n.activeFile]=e.codeInput.value,p(),m(),d(120)});e.codeInput.addEventListener("scroll",()=>{e.editorGutter.scrollTop=e.codeInput.scrollTop});e.codeInput.addEventListener("click",m);e.codeInput.addEventListener("keyup",m);e.codeInput.addEventListener("keydown",(t)=>{if((t.metaKey||t.ctrlKey)&&t.key==="Enter"){t.preventDefault(),k();return}if(t.key==="Tab"){t.preventDefault();let r=e.codeInput.selectionStart,o=e.codeInput.selectionEnd,s=e.codeInput.value;e.codeInput.value=s.slice(0,r)+"  "+s.slice(o),e.codeInput.selectionStart=e.codeInput.selectionEnd=r+2,n.files[n.activeFile]=e.codeInput.value,p(),m(),d(120)}});document.querySelectorAll(".out-tab").forEach((t)=>{t.addEventListener("click",()=>P(t.dataset.tab))});e.copyOutputBtn.addEventListener("click",async()=>{if(!n.lastResult)return;let t=n.lastResult.outputs[n.activeFile]??n.lastResult,r="";if(n.outputTab==="js")r=t.js||"";else if(n.outputTab==="dts")r=t.dts||"";else r=n.lastResult.diagnostics.map((o)=>o.raw).join(`
`);try{await navigator.clipboard.writeText(r);let o=e.copyOutputBtn.textContent;e.copyOutputBtn.textContent="Copied",setTimeout(()=>{e.copyOutputBtn.textContent=o},1200)}catch{}});e.shareBtn.addEventListener("click",async()=>{let t="#code="+U();history.replaceState(null,"",t);try{await navigator.clipboard.writeText(window.location.href);let r=e.shareBtn.textContent;e.shareBtn.textContent="Link copied",setTimeout(()=>{e.shareBtn.textContent=r},1400)}catch{}});if(!K())w(u[0].id);
