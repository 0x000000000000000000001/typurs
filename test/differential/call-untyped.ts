declare const fn: any;
declare const service: { nested: { run: any }, create: any };
fn(1);
fn<string>(1);
service.nested.run<number>("x");
service.nested.run?.<number>(1);
new service.create<number>();
new fn<string>();
fn<Missing>(absent);
unknownCall<number>();
class Caller {
  private callback: any;
  constructor() { this.callback<string>(); }
}
declare const typed: { run(n: number): void };
typed.run<string>(1);
declare const obj: { callback: unknown };
obj.callback<number>();
obj["callback"]();
