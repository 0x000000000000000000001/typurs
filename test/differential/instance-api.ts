type Ctor<T> = new (...args:any[]) => T;
interface Plugin { api?: Ctor<unknown>; register(n:number):void; }
type Api<M extends Plugin> = M['api'] extends Ctor<unknown> ? InstanceType<M['api']> : undefined;
declare class Base<M extends Record<string, Plugin>> {
  readonly service: M['service'] extends Plugin ? Api<M['service']> : undefined;
}
declare class User<M extends Record<string, Plugin>> extends Base<M> {}
declare class Service<T> {
  find(id:string):Promise<T|null>;
  all():Promise<T[]>;
}
declare class Mod<T> {
  readonly api: typeof Service<T>;
  register(n:number):void;
  constructor(config: T);
}
const modules = () => ({ service: new Mod({ id: 123 }) }) as const;
type UserType = User<ReturnType<typeof modules>>;
declare const user:UserType;
export const s = user.service;
export const a = user.service.all();
export const p = user.service.find("x").then(x => x ? x.id : null);
export const b = user.service.all().then(xs => xs.map(it => it.id));
const wrong: string = user.service;
const test: Promise<string> = user.service.find("x");
user.service.find(123);
user.service.find("y").then(x => x ? x.missing : null);
