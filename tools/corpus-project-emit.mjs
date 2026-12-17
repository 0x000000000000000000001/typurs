// A project can contain both scripts and ES modules. Compare every output
// path relative to the project root without linking or executing the code.
import { mkdtempSync, readdirSync, readFileSync, rmSync, statSync } from 'node:fs';
import { dirname, join } from 'node:path';
import vm from 'node:vm';
import { check } from './reference.mjs';
import { outcomes } from './corpus-emit.mjs';

export const projectOutcomes = () => ({ ...outcomes(), differentPaths: 0, noOutput: 0 });

function emit(compiler, cwd, outDir, file) {
  // Both drivers expect the project path immediately after --project.
  const args = compiler.args.filter(a => a !== '--noEmit' && a !== '--project');
  args.push('--noEmitOnError', '--rootDir', '.', '--outDir', outDir, '--project');
  const { result } = check({ ...compiler, args }, cwd, file);
  if (result.status !== 0 || result.diagnostics.length) throw new Error('Project emit ' + JSON.stringify(result));
  if (!statSync(outDir, { throwIfNoEntry: false })) return [];
  return readdirSync(outDir, { recursive: true }).filter(name => statSync(join(outDir, name)).isFile()).sort();
}

function parse(source) {
  try {
    new vm.Script(source);
  } catch (error) {
    if (!(error instanceof SyntaxError)) throw error;
    new vm.SourceTextModule(source);
  }
}

// TS7 can add a strict directive to scripts when reprinting. Check for
// the leading directive before reprinting so its loss cannot go unnoticed.
function leadingStrict(source) {
  const trivia = /^(?:\uFEFF)?(?:#![^\r\n]*)?(?:\s|\/\/[^\n\r]*|\/\*[\s\S]*?\*\/)*/;
  return /^(?:"use strict"|'use strict')[ \t]*(?:;|[\r\n]|$)/.test(source.slice(trivia.exec(source)[0].length));
}

export function compareProjectEmit(tsc, typurs, cwd, file) {
  // Only write outside the source tree. An emitted .js file must never
  // participate in module resolution for the other compiler.
  const scratch = mkdtempSync(join(dirname(cwd), 'outputs-'));
  try {
    const reference = emit(tsc, cwd, join(scratch, 'reference'), file);
    const actual = emit(typurs, cwd, join(scratch, 'actual'), file);
    const missing = reference.filter(name => !actual.includes(name));
    const extra = actual.filter(name => !reference.includes(name));
    if (missing.length || extra.length) return { category: 'differentPaths', missing, extra };
    if (!reference.length) return { category: 'noOutput' };
    const read = (...parts) => readFileSync(join(scratch, ...parts), 'utf8');
    // Keep an unsupported reference separate even if its text agrees.
    // Reprint those projects as a second check and keep scanning siblings.
    let unsupported;
    const finish = result => unsupported
      ? { ...unsupported, textComparison: result.category, ...(result.files ? { files: result.files } : {}) }
      : result;
    const changed = [];
    const strictChanged = new Set();
    for (const name of reference) {
      if (!name.endsWith('.js')) throw new Error('Unexpected output ' + name);
      const left = read('reference', name);
      const right = read('actual', name);
      for (const [source, category] of [[left, 'unparsedReference'], [right, 'invalidJs']]) {
        try {
          parse(source);
        } catch (error) {
          if (!(error instanceof SyntaxError)) throw error;
          const issue = { category, file: name, reason: error.message };
          if (category === 'invalidJs') return issue;
          unsupported ??= issue;
          break;
        }
      }
      if (left !== right) {
        changed.push(name);
        if (leadingStrict(left) !== leadingStrict(right)) strictChanged.add(name);
      }
    }
    if (!changed.length) return finish({ category: 'identical' });

    // Reprint only changed files. Supply every input explicitly and prevent
    // resolution from pulling in neighboring JS or the original TS sources.
    const files = changed.flatMap(name => [join('reference', name), join('actual', name)]);
    const args = ['--ignoreConfig', '--pretty', 'false', '--noResolve', '--moduleDetection', 'legacy',
      '--module', 'esnext', '--target', 'esnext', '--allowJs', '--noCheck', '--removeComments',
      '--rootDir', '.', '--outDir', 'normalized', ...files.slice(0, -1)];
    const { result } = check({ ...tsc, args }, scratch, files.at(-1));
    if (result.status !== 0 || result.diagnostics.length) throw new Error('Project reprint ' + JSON.stringify(result));
    const filesDiffer = changed.filter(name => strictChanged.has(name) ||
      read('normalized', 'reference', name) !== read('normalized', 'actual', name));
    return finish(filesDiffer.length ? { category: 'different', files: filesDiffer } : { category: 'normalized' });
  } catch (error) {
    return { category: 'failedEmit', reason: error.message };
  } finally {
    rmSync(scratch, { recursive: true, force: true });
  }
}
