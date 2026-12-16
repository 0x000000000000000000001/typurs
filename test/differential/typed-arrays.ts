declare function timestamp(): Uint8Array;
declare function sign(input: Uint8Array<ArrayBufferLike>): Uint8Array<ArrayBuffer>;
const signature = sign(timestamp());
const buffer: ArrayBuffer = signature.buffer;
const view: ArrayBufferView<ArrayBuffer> = new DataView(buffer);
const data = new Uint8Array(view.buffer, 0, view.byteLength);
const fromArray = new Uint8Array([0x61, 0x62, 0x63]);
const bytes: ArrayLike<number> = fromArray;
data.set(bytes, 1);
const hex: string = Uint8Array.fromHex("01").toHex();
const result = data.setFromHex("1234");
const read:number = result.read;
const shared = new Uint8Array(new SharedArrayBuffer(16));
const preserved: SharedArrayBuffer = shared.subarray(1).buffer;
const copied: ArrayBuffer = shared.slice().buffer;
const converted: Uint8Array<ArrayBuffer> = shared.map(n => n * 2);
const words = new Uint16Array(buffer);
const table = new DataView(buffer);
table.setUint16(0, words[1], true);
const word:number = table.getUint16(0,true);
function size(value:unknown) {
  if (ArrayBuffer.isView(value)) return value.byteLength;
  return 0;
}
