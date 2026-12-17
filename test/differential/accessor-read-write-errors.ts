const key = Symbol();
const sample = {
  get value(): number { return 1; },
  set value(arg: string) {},
  get [key](): number { return 3; },
  set [key](arg: boolean) {},
  set title(arg: string) {},
  update() { this.value = 2; }
};
sample.value = 2;
sample["value"] = 2;
sample.value += 1;
sample.value ??= 4;
sample[key] = 3;
const wrong: string = sample.value;
const clone = { ...sample };
clone.title = "hi";
clone.value = 4;
const asConst = { get val(): number { return 1; }, set val(n: string) {} } as const;
asConst.val = "ok";
asConst.val = 4;
interface View { get foo(): number; set foo(v: string); }
declare const view: View;
view.foo = "hello";
view.foo = 3;
class RecordBox {
  get value(): number { return 1; }
  set value(v: string) {}
  static get x(): number { return 1; }
  static set x(v: boolean) {}
}
const record = new RecordBox();
record.value = "ok";
record.value = 3;
RecordBox.x = false;
RecordBox.x = 2;
