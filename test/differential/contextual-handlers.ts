interface EventMap { id: string }
interface Handler<T> { (input:T, output:{send(value:string):void}): unknown; }
interface Router {
  <T=EventMap>(path:string, ...handlers:Array<Handler<T>>):void;
  (path:string, disabled:boolean):void;
}
interface Base { get: Router; }
interface Child extends Base { own:string }
interface Grandchild extends Child { enabled: boolean }
declare const base:Base;
declare const child:Child;
declare const grand:Grandchild;
base.get('path',(q,r)=>r.send(q.id));
child.get('path',(q,r)=>r.send(q.id));
grand.get('path',(q,r)=>r.send(q.id));
base.get('path',(q,r)=>r.missing(q.id));
grand.get('path',(q,r)=>r.send(q.missing));
declare function withCallback<T>(item:T,...handlers: Array<Handler<T>>): void;
withCallback({id:'s'}, (q,r)=>r.send(q.id));
withCallback({id:3}, (q,r)=>r.send(q.missing));
declare function plain<T>(item:T,...handlers: Handler<T>[]):void;
plain({id:"s"},(q,r)=>r.send(q.id));
plain({id:3},(q,r)=>r.send(q.missing));
interface GenericRouter<T = EventMap> { route: (path: string, ...handlers: Handler<T>[]) => void }
interface Root extends GenericRouter { name:string }
interface Leaf extends Root { title:string }
declare const leaf: Leaf;
leaf.route('test', (q,r) => r.send(q.id));
leaf.route('test', (q,r) => r.send(q.unknown));
