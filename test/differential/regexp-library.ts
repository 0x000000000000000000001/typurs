const r = new RegExp("abc");
const m = r.exec("abc");
if (m) {
    const x: string = m[0];
    const y: number = m.index;
    const i: [number,number] | undefined = m.indices?.[1];
    const n: string | undefined = m.groups?.name;
}
const matches: string[] | null = "abc".match(/abc/);
const escaped = RegExp.escape(r.source);
const copy: RegExpConstructor = RegExp;
class Re extends RegExp {}
new Re(r, "gu").lastIndex = 0;
const e: PropertyKey = Symbol("e");
const d: PropertyKey = 12;
const h: PropertyKey = "test";
const q: string = encodeURI(encodeURIComponent(true));
const tags: typeof RegExp = globalThis.RegExp;
