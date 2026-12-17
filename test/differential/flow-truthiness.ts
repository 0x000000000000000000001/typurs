function inspect(flag: boolean, text: "" | "ok" | undefined, opt: { id: string } | null) {
  if (text) {
    const value: "ok" = text;
    const empty: "" = text;
  } else {
    const rest: "" | undefined = text;
  }
  if (!flag) {
    const yes: true = flag;
    const no: false = flag;
  }
  if (!opt) {
    const absent: null = opt;
    const present: { id: string } = opt;
  }
}
function propagate(input: boolean | number) {
  let first: boolean | number;
  let second: boolean | number;
  if (first = input) {
    const a: number | true = input;
    const b: number | true = first;
  }
  return (first = input) || (typeof input === "number"
    ? input.toFixed()
    : (second = input) && input.toString());
}
function assignmentFailure(x: number) {
  if (x = "oops") x.toFixed();
  if (unknownName = true) return;
}
function switched(input: string | number) {
  (input = 0) || input.toFixed();
  (input = "") && input.length;
}
