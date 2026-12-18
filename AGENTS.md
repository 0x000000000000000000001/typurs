# typurs

The goal is a complete TypeScript 7 compiler in PureScript, built natively
with purust. Verify projects, parsing, type checking, diagnostics and emit
against the pinned TypeScript 7 compiler. Demonstrate reproducible gains
on representative projects doing equivalent work, with tests and a demo
that make the contributions of PureScript and purust clear.

## Maintainability and portability

These are success criteria throughout development. For every change, ask
whether the code would be natural to write with an ideal compiler.

- Keep the compiler core idiomatic, functional, immutable PureScript that
  can run on other backends. Prefer ordinary recursion, pattern matching,
  composition and persistent data structures. Avoid manual uncurrying or
  pervasive use of `Ref`, `Effect` and `ST` to steer a backend.
- Keep I/O and justified native primitives behind explicit boundaries.
  Keep TypeScript semantics in PureScript. Explain what the FFI contributes
  in demonstrations, including any acceleration implemented in Rust.
- Put TypeScript algorithms here, reusable abstractions in libraries,
  preservation of typed IR in mu, general target-independent transforms
  in PBO when it is on the compilation path, and Rust representation and
  ownership decisions in purust.
- Revisit existing accommodations progressively, including recursion in
  `Check/Types.purs`, identity caches in `Parallel.rs`, `NameIndex` and
  scanner storage. Retain useful optimizations until a general replacement
  has demonstrated correctness and performance.

## Evidence and release isolation

Inspect generated code and profile on the target before optimizing. For
toolchain changes, isolate a small example independent of TypeScript, test
variants and fallback paths, and check semantics and repeated timings.
Use the documented altbak.pub baselines where applicable. Keep workload
selection, compiler flags, dependencies and outputs comparable. Never
specialize an optimization to a benchmark. Record the actual revisions
used and make the scope of each result clear.

Keep toolchain development isolated on the development line. Preserve
purust's main branch, v1.0.0 tag, published artifacts, npm distribution
and installation procedure. A benchmark made with an earlier bootstrap
does not establish the performance of purust 1.0.0.
