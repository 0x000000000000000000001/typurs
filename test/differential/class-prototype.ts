class Parcel<T> {
  readonly code = 1;
  value!: T;
  private internal = 2;
}
class Box extends Parcel<string> { width = 3 }
const Alias = Parcel;
const unchecked: boolean = Alias.prototype.value;
const own: { prototype: Box } = Box;
const key: keyof typeof Box = "prototype";
const valid: string = Box["prototype"].value;
const bad: number = Box.prototype.value;
Box.prototype.code = 7;
Box.prototype.internal;
Box.prototype.absent;
new Box().prototype;
class Wrong { static prototype: number; }
class Duplicate { static prototype() {} }
