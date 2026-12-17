const point = {
  _x: 2,
  get x() { return this._x; },
  set x(value) { this._x = value; },
  set title(value) { value.toUpperCase(); },
  get title(): string { return "origin"; },
  get label() { return this.title; },
  get<T>(value: T) { return value; },
  set(value: number) { this._x = value; }
};
point.x = 3;
point.title = "new";
const x: number = point.x;
const name: string = point.get(point.title);
const named = { get "name"() { return 1; }, set name(n) { n.toFixed(); } };
const slot = Symbol();
const indexed = { get [slot]() { return "ok"; }, set [slot](v) { v.toUpperCase(); } };
indexed[slot] = "next";
const count = { get n() { return 1; } } as const;
const value: number = count.n;
