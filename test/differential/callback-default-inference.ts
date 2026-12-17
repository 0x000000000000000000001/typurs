declare const start: number;
const narrow: (c: 1 | 2) => void = (c = start) => {
  const wrong: 1 | 2 = c;
};
const exact: (c: 1 | 2) => void = (c = 1) => {
  const ok: 1 | 2 = c;
};
const bad: (c: number) => void = (c = "no") => {};
const explicit: (c: number) => void = (c: number = "no") => {};

declare function methods<T, Hooks extends Record<string, (item: T, ...rest: never[]) => unknown>>(
  item: T, hooks: Hooks
): Hooks;
const books = methods({ title: "Short" }, {
  title: (book, limit = 3) => book.title.length + limit,
});
const wrong: string = books.title({ title: "Book" });
books.title({ title: "Book" }, true);
