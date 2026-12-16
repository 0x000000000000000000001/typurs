<p align="center">
  <img src="assets/typurs-logo-badge.svg" alt="PureScript and TypeScript" width="216" height="80" />
</p>

<h1 align="center">typurs</h1>

<p align="center">
  <strong>Building the fastest TypeScript compiler.</strong>
</p>

<p align="center">
  <a href="https://github.com/purescript/purescript"><strong>PureScript</strong></a> for maintainability.
  <strong>Rust</strong> for speed.
  Compiled by <a href="https://github.com/0x000000000000000000001/purust"><strong>purust</strong></a>.
</p>

---

**typurs** is an experimental rewrite of the TypeScript 7 compiler. We write the scanner, parser, type checker and JavaScript emitter in PureScript. [purust](https://github.com/0x000000000000000000001/purust) turns that code into Rust and builds a standalone native executable.

## Why PureScript?

What does it take to reject `"blue"` here?

```ts
type Theme = "light" | "dark";
const theme: Theme = "blue";
```

These two branches come straight from the typurs type checker.

```purescript
TUnion ts, _ -> A.all (\t -> check t dst) ts
_, TUnion ts -> A.any (check src) ts
```

If the source is a union, **every** member has to fit. If the target is a union, **one** match is enough. Here the second branch tries both options and finds no match.

Both typurs and TypeScript 7 report the same error.

```text
union.ts(2,7): error TS2322: Type '"blue"' is not assignable to type 'Theme'.
```

## Where we are

The prototype checks a subset of TypeScript and emits modern JavaScript. We're testing it against TypeScript 7 one case at a time. The goal is to beat it on real projects while keeping the rules this easy to read.
