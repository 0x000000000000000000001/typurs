interface Message { id: string }
interface RequestMsg extends Message { proof: string }
interface Context<M extends Message> { message: M }
interface Protocol<M extends Message = Message> {
  process(ctx: Context<M>): Promise<void>;
}
declare abstract class Base<M extends Message = Message> implements Protocol<M> {
  abstract process(ctx: Context<M>): Promise<void>;
}
declare class V1 extends Base implements Protocol<RequestMsg> {
  process(ctx: Context<RequestMsg>): Promise<void>;
}
declare class V2<M extends Message> extends Base implements Protocol<M> {
  process(ctx: Context<M>): Promise<void>;
}
const protocols: Protocol[] = [new V1(), new V2<RequestMsg>()];
