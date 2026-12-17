interface Branch {
  next?: Branch;
  children: readonly Branch[];
  selected?: number;
  label: string;
}
function step(root: Branch) {
  let current: Branch | undefined = root;
  while (current) {
    const { children: options, selected = 0, label } = current;
    const follow: Branch | undefined = options[selected];
    current = follow;
  }
}
function project(root: Branch) {
  let cursor: Branch | undefined = root;
  while (cursor) {
    const { next, label } = cursor;
    const chosen = next;
    cursor = chosen;
  }
}
function annotation(root: Branch) {
  let cursor: Branch | undefined = root;
  while (cursor) {
    const { next }: Branch = cursor;
    cursor = next;
  }
}
function unchanged(cursor: Branch | undefined) {
  while (cursor) {
    const { next } = cursor;
    cursor = next;
  }
}
function noBackEdge(root: Branch) {
  let cursor: Branch | undefined = root;
  while (cursor) {
    const { next } = cursor;
    cursor = next;
    break;
  }
}
declare function lookup(item: Branch): Branch | undefined;
declare function keep<T>(item: T): T;
function signatures(root: Branch) {
  let cursor: Branch | undefined = root;
  while (cursor) {
    const next = lookup(cursor);
    cursor = next;
  }
  cursor = root;
  while (cursor) {
    const next = keep(cursor.next);
    cursor = next;
  }
}
