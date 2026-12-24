// Demonstrative TypeScript presets for the typurs browser playground.

export function generateSyntheticBenchmark(count = 120) {
  const n = Math.max(10, Math.min(600, Math.floor(count)));
  const lines = [
    `// Synthetic typurs benchmark (${n} typed records, mapped projections & checked functions)`,
    'export type ReadonlyProps<T> = { readonly [K in keyof T]: T[K] };',
    'export type TagOf<T> = T extends { readonly kind: infer K } ? K : never;',
    '',
  ];

  for (let i = 0; i < n; i++) {
    lines.push(
      `export interface Node${i} { readonly kind: "node_${i}"; id: number; weight: number; label: string; active: boolean; }`,
      `export type FrozenNode${i} = ReadonlyProps<Node${i}>;`,
      `export function scoreNode${i}(n: FrozenNode${i}): number { return n.active ? n.id + n.weight : n.weight; }`
    );
  }

  lines.push('');
  const unionMembers = Array.from({ length: Math.min(n, 32) }, (_, i) => `Node${i}`).join(' | ');
  lines.push(
    `export type SampleUnion = ${unionMembers};`,
    'export type SampleTag = TagOf<SampleUnion>;',
    '',
    'export function totalScore(items: readonly Node0[]): number {',
    '  let sum = 0;',
    '  for (const item of items) {',
    '    sum += scoreNode0(item);',
    '  }',
    '  return sum;',
    '}',
    '',
    'export const sample: number = totalScore([',
    '  { kind: "node_0", id: 1, weight: 40, label: "alpha", active: true },',
    '  { kind: "node_0", id: 2, weight: 12, label: "beta", active: false },',
    ']);',
    ''
  );
  return lines.join('\n');
}

export const PRESETS = [
  {
    id: 'mapped-conditional',
    label: 'Mapped & Conditional Types',
    description: 'Key remapping, template literal keys, conditional infer, and mapped projections.',
    entry: 'main.ts',
    expectErrors: false,
    options: { declaration: true, noUncheckedIndexedAccess: false, noCheck: false, noEmitOnError: false },
    files: {
      'main.ts': `// Mapped types with key remapping, template literals, and conditional inference

type EventMap = {
  click: { x: number; y: number };
  resize: { width: number; height: number };
  close: void;
};

type Handlers<E> = {
  [K in keyof E as \`on\${Capitalize<string & K>}\`]: (payload: E[K]) => void;
};

type PayloadOf<T> = T extends (payload: infer P) => void ? P : never;

type ClickPayload = PayloadOf<Handlers<EventMap>["onClick"]>;

type PickByValue<T, V> = {
  [K in keyof T as T[K] extends V ? K : never]: T[K];
};

interface Metrics {
  service: string;
  parseMs: number;
  checkMs: number;
  emitMs: number;
  healthy: boolean;
}

type NumericMetrics = PickByValue<Metrics, number>;

export function sumMetrics(m: NumericMetrics): number {
  return m.parseMs + m.checkMs + m.emitMs;
}

export const handlers: Handlers<EventMap> = {
  onClick: (pos: ClickPayload) => {
    console.log(pos.x, pos.y);
  },
  onResize: ({ width, height }) => {
    console.log(width * height);
  },
  onClose: () => {},
};

export const totalMs = sumMetrics({ parseMs: 1.4, checkMs: 2.8, emitMs: 0.6 });
`,
    },
  },
  {
    id: 'generics-inference',
    label: 'Generics & Inference',
    description: 'Constrained generics, contextual typing, satisfies, and readonly tuples.',
    entry: 'main.ts',
    expectErrors: false,
    options: { declaration: true, noUncheckedIndexedAccess: false, noCheck: false, noEmitOnError: false },
    files: {
      'main.ts': `// Generic constraints, contextual callback inference, and satisfies

export interface Entry<K extends string, V> {
  readonly key: K;
  readonly value: V;
}

export function pluck<T, K extends keyof T>(items: readonly T[], key: K): T[K][] {
  return items.map(item => item[key]);
}

export function mapRecord<K extends string, A, B>(
  record: Record<K, A>,
  fn: (value: A, key: K) => B
): Record<K, B> {
  const out = {} as Record<K, B>;
  for (const key of Object.keys(record) as K[]) {
    out[key] = fn(record[key], key);
  }
  return out;
}

const compilers = [
  { name: "typurs", lang: "PureScript", native: true },
  { name: "tsgo", lang: "Go", native: true },
  { name: "tsc", lang: "TypeScript", native: false },
] as const;

export const names = pluck(compilers, "name");

export const palette = {
  ok: [52, 211, 153],
  warn: [251, 191, 36],
  err: [251, 113, 133],
} satisfies Record<string, readonly [number, number, number]>;

export const cssColors = mapRecord(palette, ([r, g, b]) => \`rgb(\${r}, \${g}, \${b})\`);
`,
    },
  },
  {
    id: 'narrowing-adt',
    label: 'Narrowing & ADTs',
    description: 'Discriminated unions, custom type predicates, and exhaustiveness checks.',
    entry: 'main.ts',
    expectErrors: false,
    options: { declaration: true, noUncheckedIndexedAccess: false, noCheck: false, noEmitOnError: false },
    files: {
      'main.ts': `// Algebraic data types, control-flow narrowing, and exhaustiveness checks

export type Expr =
  | { readonly tag: "lit"; readonly value: number }
  | { readonly tag: "neg"; readonly inner: Expr }
  | { readonly tag: "add"; readonly left: Expr; readonly right: Expr }
  | { readonly tag: "mul"; readonly left: Expr; readonly right: Expr };

function assertNever(value: never): never {
  throw new Error("Unexpected variant: " + String(value));
}

export function isLiteral(expr: Expr): expr is { readonly tag: "lit"; readonly value: number } {
  return expr.tag === "lit";
}

export function evaluate(expr: Expr): number {
  switch (expr.tag) {
    case "lit":
      return expr.value;
    case "neg":
      return -evaluate(expr.inner);
    case "add":
      return evaluate(expr.left) + evaluate(expr.right);
    case "mul":
      return evaluate(expr.left) * evaluate(expr.right);
    default:
      return assertNever(expr);
  }
}

export function describe(expr: Expr): string {
  if (isLiteral(expr)) {
    return \`lit(\${expr.value})\`;
  }
  return expr.tag;
}

const program: Expr = {
  tag: "mul",
  left: { tag: "add", left: { tag: "lit", value: 2 }, right: { tag: "lit", value: 5 } },
  right: { tag: "neg", inner: { tag: "lit", value: 6 } },
};

export const answer = evaluate(program);
export const summary = describe(program);
`,
    },
  },
  {
    id: 'type-errors',
    label: 'Type Errors (Diagnostics)',
    description: 'Intentional type errors showcasing line/column diagnostics and error codes.',
    entry: 'main.ts',
    expectErrors: true,
    options: { declaration: false, noUncheckedIndexedAccess: true, noCheck: false, noEmitOnError: false },
    files: {
      'main.ts': `// Intentional type errors: click any diagnostic to jump directly to its line

interface User {
  id: number;
  name: string;
  role: "admin" | "member";
}

function greet(user: User): string {
  return \`Hello, \${user.name} (\${user.role})\`;
}

// 1. Property type mismatch + invalid union literal
const alice: User = {
  id: "42",
  name: "Alice",
  role: "owner",
};

// 2. Missing required property 'role'
const bob: User = {
  id: 7,
  name: "Bob",
};

// 3. With --noUncheckedIndexedAccess, array reads include undefined
const scores: number[] = [10, 20, 30];
const firstScore: number = scores[0];

// 4. Return type mismatch
function double(n: number): number {
  return String(n * 2);
}

export const output = [greet(alice), greet(bob), firstScore, double(21)];
`,
    },
  },
  {
    id: 'multi-file',
    label: 'Multi-File Project',
    description: 'Three virtual modules with relative imports, shared types, and cross-file checking.',
    entry: 'main.ts',
    expectErrors: false,
    options: { declaration: true, noUncheckedIndexedAccess: false, noCheck: false, noEmitOnError: false },
    files: {
      'domain.ts': `export type Currency = "EUR" | "USD";

export interface LineItem {
  readonly sku: string;
  readonly unitCents: number;
  readonly qty: number;
}

export interface Invoice {
  readonly id: string;
  readonly currency: Currency;
  readonly items: readonly LineItem[];
}

export function subtotalCents(items: readonly LineItem[]): number {
  return items.reduce((sum, item) => sum + item.unitCents * item.qty, 0);
}

export function applyDiscount(cents: number, percent: number): number {
  const clamped = Math.max(0, Math.min(100, percent));
  return Math.round(cents * (1 - clamped / 100));
}
`,
      'format.ts': `import type { Currency, Invoice } from "./domain";
import { applyDiscount, subtotalCents } from "./domain";

export function formatMoney(cents: number, currency: Currency): string {
  const symbol = currency === "EUR" ? "EUR" : "USD";
  return \`\${(cents / 100).toFixed(2)} \${symbol}\`;
}

export function renderSummary(invoice: Invoice, discountPercent: number): string {
  const gross = subtotalCents(invoice.items);
  const net = applyDiscount(gross, discountPercent);
  return \`Invoice #\${invoice.id}: \${formatMoney(net, invoice.currency)} (before discount: \${formatMoney(gross, invoice.currency)})\`;
}
`,
      'main.ts': `import type { Invoice } from "./domain";
import { renderSummary } from "./format";

const invoice: Invoice = {
  id: "2026-0042",
  currency: "EUR",
  items: [
    { sku: "CORE-TS", unitCents: 4900, qty: 2 },
    { sku: "NATIVE-RS", unitCents: 12500, qty: 1 },
  ],
};

export const receipt: string = renderSummary(invoice, 15);
`,
    },
  },
  {
    id: 'synthetic-bench',
    label: 'Synthetic Benchmark',
    description: 'Generated multi-declaration module to observe live parse / check / emit timings.',
    entry: 'bench.ts',
    expectErrors: false,
    isBenchmark: true,
    defaultBenchSize: 120,
    options: { declaration: false, noUncheckedIndexedAccess: false, noCheck: false, noEmitOnError: false },
    files: {
      'bench.ts': generateSyntheticBenchmark(120),
    },
  },
];
