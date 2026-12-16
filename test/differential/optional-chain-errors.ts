interface Entry {
  nested: { name: string };
  tags: string[];
  count: number;
  details?: { score: number };
  format?: (s: string) => string;
}
function demo(data: Entry | null, full: Entry, fn?: (n: number) => string) {
  const name: string = data?.nested.name;
  const tag: string = data?.tags?.[0];
  const missing = data?.unknown;
  const maybe = data?.details.score;
  const grouped = (data?.nested).name;
  const groupedIndex = (data?.tags)[0];
  const score: number = data?.format?.(4);
  const number: number = fn?.(42);
  const wrong = fn?.("bad");
  const unavailable = data?.format("x");
  const arithmetic = data?.count + 1;
  data?.nested.name = "value";
  data?.count++;
  data?.nested.name++;
  full?.count = 2;
  full?.count++;
}
