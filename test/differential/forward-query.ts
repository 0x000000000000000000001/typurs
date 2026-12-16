type Ctor<T> = new (...args:any[]) => T;
declare class Api<T> {find(s:string):Promise<T|null>}
declare class PluginApi<T> { readonly api: typeof Api<T>; constructor(config:T); }
type Entry<M extends {api:Ctor<unknown>}> = InstanceType<M['api']>;
declare class Client<T extends {route: {api:Ctor<unknown>}}> { app: Entry<T['route']>; }
const consume=(owner:Owner)=>owner.app.find("a").then(r=>r ? r.id : null);
const wrong=(owner:Owner)=>owner.app.find("a").then(r=>r ? r.missing : null);
const build = (id:number)=>({route:new PluginApi({id})}) as const;
type Owner = Client<ReturnType<typeof build>>;
const later=(owner:Owner)=>owner.app.find("a").then(r=>r ? r.id : null);
const alsoWrong=(owner:Owner)=>owner.app.find("a").then(r=>r ? r.missing : null);
const premature = makeLabel();
const makeLabel = () => "ready";
type Label = ReturnType<typeof makeLabel>;
