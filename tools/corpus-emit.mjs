// Additional output checks for files accepted by both compilers. Never link
// or evaluate any upstream module. Reprinting ignores comments and formatting.
import { readFileSync, readdirSync, rmSync } from 'node:fs';
import { join } from 'node:path';
import vm from 'node:vm';
import { check } from './reference.mjs';

export const outcomes = () => ({
  identical: 0, normalized: 0, different: 0, unparsedReference: 0, invalidJs: 0, failedEmit: 0,
});

export function compareEmit(tsc, typurs, cwd, file) {
  function emit(compiler, dir) {
    const args = [...compiler.args.filter(a => a !== '--noEmit'), '--noEmitOnError', '--outDir', dir];
    const { result } = check({ ...compiler, args }, cwd, file);
    if (result.status !== 0 || result.diagnostics.length) throw new Error(dir + ' emit ' + JSON.stringify(result));
    const files = readdirSync(join(cwd, dir), { recursive: true });
    if (files.length !== 1 || files[0] !== 'case.js') throw new Error(dir + ' emitted ' + files.join(', '));
    return readFileSync(join(cwd, dir, 'case.js'), 'utf8');
  }
  let unsupported;
  try {
    const reference = emit(tsc, 'reference');
    const actual = emit(typurs, 'actual');
    // A reference can use ESNext syntax that the host Node lacks.
    // Preserve that result and still compare the two printed programs.
    for (const [source, category] of [[reference, 'unparsedReference'], [actual, 'invalidJs']]) {
      try {
        new vm.SourceTextModule(source);
      } catch (error) {
        if (!(error instanceof SyntaxError)) throw error;
        if (category === 'unparsedReference') unsupported = { category, reason: error.message };
        else if (!unsupported) return { category, reason: error.message };
      }
    }
    const finish = category => unsupported ? { ...unsupported, textComparison: category } : { category };
    if (actual === reference) return finish('identical');
    const args = [...tsc.args.filter(a => a !== '--noEmit'), '--allowJs', '--noCheck', '--removeComments',
      '--outDir', 'normalized', 'reference/case.js'];
    const { result } = check({ ...tsc, args }, cwd, 'actual/case.js');
    if (result.status !== 0 || result.diagnostics.length) throw new Error('Reprint failed ' + JSON.stringify(result));
    const read = dir => readFileSync(join(cwd, 'normalized', dir, 'case.js'), 'utf8');
    return finish(read('reference') === read('actual') ? 'normalized' : 'different');
  } catch (error) {
    if (unsupported) return { ...unsupported, textComparison: 'failedEmit', reprintError: error.message };
    return { category: 'failedEmit', reason: error.message };
  } finally {
    for (const dir of ['reference', 'actual', 'normalized']) rmSync(join(cwd, dir), { recursive: true, force: true });
  }
}
