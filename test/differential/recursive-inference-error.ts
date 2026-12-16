interface NodeBox<T> { child: NodeBox<NodeBox<T>>; content: T }
declare const root: NodeBox<string>;
function get<T>(box: NodeBox<T>): T { return box.content }
const answer: string = get(root);
const error: number = get(root);
