type Bad = NoInfer<Bad>;
type Pass<T> = NoInfer<T>;
type Forwarded = Pass<Forwarded>;
type NodeShape = NoInfer<{ next?: NodeShape }>;
declare const node: NodeShape;
const nextNode: NodeShape | undefined = node.next;
