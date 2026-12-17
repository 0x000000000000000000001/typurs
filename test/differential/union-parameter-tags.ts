type State = { state: "done"; id: string } | {state: "failed"; reason: string} | {state: "waiting" | "pending"};
type Source = {state: "done"; key: string} | {state: "failed"; reason: string} | {state: "waiting" | "pending"};
declare const source: Source;
declare function consume(s: State): void;
consume(source.state === "done" ? { state: "done", id: source.key } : source);
consume({ state: "waiting", id: "unexpected" });
function forward<T extends State>(value: T): State {
  consume(value);
  const narrow: {state:"done"} = value;
  return value;
}
type Result = "good" | "missing";
function convert<T extends Result>(value: T): "good" | "missing" { return value; }
