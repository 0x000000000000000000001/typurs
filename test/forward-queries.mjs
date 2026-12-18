import { withDiagnostics } from './check-diagnostics.mjs';

// Inference can reach a later initializer through its type, with no
// value reference from the declaration that needs it.
withDiagnostics('forward-queries', verify => {
  for (const declarations of [
    'const early = (null as any as typeof late).answer;',
    'const early = (null as any as Wrapped).answer; type Wrapped = typeof late;',
    'const early = read().answer; declare function read(): typeof late;',
    'const start = { answer: 42 }; let early = start.answer;',
    'const start = { answer: 42 }; const { answer: early } = start;',
    'const { inner: { early } } = { inner: { early: 42 } };',
    'let [early] = [42];',
    'const { answer: early = 0 }: { answer?: number } = {};',
  ]) {
    const source = `${declarations}
const late = { answer: 42 };`;
    verify('const ok: typeof early = 0;\n' + source);
    verify('const bad: typeof early = "bad";\n' + source, [2322]);
  }
});
