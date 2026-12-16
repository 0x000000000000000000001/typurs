interface Packet { id: string }
let item: string | Packet;
if (typeof item !== "string") {
  item.id;
}
declare const other: string | Packet;
if (typeof other !== "string") {
  const valid: string = other.id;
}
