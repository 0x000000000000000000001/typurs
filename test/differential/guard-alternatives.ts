function inspect(value: number | string | boolean) {
  if (typeof value === "number" || typeof value === "string") {
    const ok: number | string = value;
    const wrong: boolean = value;
  } else {
    const flag: boolean = value;
  }
  if (!(typeof value !== "string" && typeof value !== "number")) {
    const ok: number | string = value;
    const wrong: boolean = value;
  }
}

function call(fn: ((n: number) => string) | string) {
  if (typeof fn === "function") {
    fn(42);
    fn("abc");
  } else fn.toLowerCase();
}

function check(value: unknown) {
  if (typeof value === "object") value.toString();
  if (typeof value === "object" && value) value.toString();
}

function first(values: string[] | null) {
  values! && values[0];
  values?.[0]! && values[0];
  values[0];
}
