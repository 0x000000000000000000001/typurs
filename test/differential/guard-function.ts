function run(value: unknown) {
  if (typeof value !== "function") return;
  const n: number = value.length;
  value.call(null, 1, 2);
  value.apply(undefined, ["x"]);
  value.bind(null);
  value();
  value.call();
  value<string>();
  const bad: string = value.length;
  value.noSuchKey;
}

function safeInvoke<T>(value: T) {
  if (typeof value === "function") {
    const original: T = value;
    const fn: Function = value;
    const bad: number = value;
    value(1);
  }
}

function inspect<T, K extends keyof T>(source: T, key: K) {
  const operation = source[key];
  if (typeof operation === "function") {
    operation.call(source);
    const original: T[K] = operation;
    const bad: boolean = operation;
  }
}

declare const callable: Function;
const alsoAnObject: object = callable;
const wrongPrimitive: string = callable;
