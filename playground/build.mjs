#!/usr/bin/env bun
// Builds the static browser playground into docs/ without touching docs/assets/.
import fs from 'node:fs';
import path from 'node:path';
import zlib from 'node:zlib';
import { fileURLToPath } from 'node:url';

const playgroundDir = path.dirname(fileURLToPath(import.meta.url));
const repoRoot = path.resolve(playgroundDir, '..');
const portableDir = path.join(repoRoot, 'output', 'portable');
const docsDir = path.join(repoRoot, 'docs');
const docsPlaygroundDir = path.join(docsDir, 'playground');
const shimsDir = path.join(playgroundDir, 'shims');

const workerOnly = process.argv.includes('--worker-only');

const compilerEntry = path.join(portableDir, 'Typurs.Compiler', 'index.js');
if (!fs.existsSync(compilerEntry)) {
  console.error(`Missing ${compilerEntry}. Run 'make portable' (or 'sh tools/typecheck.sh --portable') first.`);
  process.exit(1);
}

// Exact arities of curried PureScript functions to instrument for parse / emit timing.
const TIMING_TARGETS = new Map([
  [path.join(portableDir, 'Typurs.Scanner', 'index.js'), {
    timer: 'timeParse',
    fns: [
      ['scan', 1],
      ['scanSource', 1],
    ],
  }],
  [path.join(portableDir, 'Typurs.Parser', 'index.js'), {
    timer: 'timeParse',
    fns: [
      ['parse', 5],
      ['parseWithEnums', 6],
      ['parseRange', 7],
    ],
  }],
  [path.join(portableDir, 'Typurs.Emit', 'index.js'), {
    timer: 'timeEmit',
    fns: [
      ['emit', 6],
    ],
  }],
  [path.join(portableDir, 'Typurs.Declarations', 'index.js'), {
    timer: 'timeEmit',
    fns: [
      ['declarations', 4],
      ['declarationsFor', 10],
    ],
  }],
]);

function instrumentModule(filePath, source, spec) {
  const exportIdx = source.lastIndexOf('\nexport {');
  if (exportIdx === -1) {
    throw new Error(`Could not locate export block in ${filePath}`);
  }
  const head = source.slice(0, exportIdx);
  let tail = source.slice(exportIdx);

  const timingPath = path.join(shimsDir, 'timing.js').replaceAll('\\', '/');
  const importLine = `import { ${spec.timer} as __typursTimer, wrapCurried as __typursWrap } from ${JSON.stringify(timingPath)};`;
  const wrappers = [];

  for (const [name, arity] of spec.fns) {
    const wrappedName = `__timed_${name}`;
    wrappers.push(`const ${wrappedName} = __typursWrap(${arity}, __typursTimer, ${name});`);
    const re = new RegExp(`(^|\\n)(\\s*)${name}(\\s*[,\\n}])`);
    if (!re.test(tail)) {
      throw new Error(`Expected export '${name}' in ${filePath}`);
    }
    tail = tail.replace(re, `$1$2${wrappedName} as ${name}$3`);
  }

  return `${importLine}\n${head}\n${wrappers.join('\n')}${tail}`;
}

const typursBrowserPlugin = {
  name: 'typurs-browser-shims',
  setup(build) {
    const systemForeign = path.join(portableDir, 'Typurs.System', 'foreign.js');
    const projectForeign = path.join(portableDir, 'Typurs.Project', 'foreign.js');

    build.onResolve({ filter: /foreign\.js$/ }, args => {
      const resolved = path.resolve(args.resolveDir, args.path);
      if (resolved === systemForeign) {
        return { path: path.join(shimsDir, 'system.js') };
      }
      if (resolved === projectForeign) {
        return { path: path.join(shimsDir, 'project.js') };
      }
      return undefined;
    });

    build.onLoad({ filter: /output\/portable\/Typurs\.(Scanner|Parser|Emit|Declarations)\/index\.js$/ }, args => {
      const resolved = path.resolve(args.path);
      const spec = TIMING_TARGETS.get(resolved);
      if (!spec) return undefined;
      const original = fs.readFileSync(resolved, 'utf8');
      return {
        contents: instrumentModule(resolved, original, spec),
        loader: 'js',
      };
    });
  },
};

fs.mkdirSync(docsPlaygroundDir, { recursive: true });

// 1. Bundle the in-memory compiler worker (IIFE so classic Worker() works everywhere).
const workerBuild = await Bun.build({
  entrypoints: [path.join(playgroundDir, 'worker-entry.js')],
  outdir: docsPlaygroundDir,
  naming: 'worker.js',
  target: 'browser',
  format: 'iife',
  minify: true,
  sourcemap: 'none',
  plugins: [typursBrowserPlugin],
});

if (!workerBuild.success) {
  console.error('Worker build failed:');
  for (const log of workerBuild.logs) console.error(log);
  process.exit(1);
}

const workerPath = path.join(docsPlaygroundDir, 'worker.js');
const workerBytes = fs.readFileSync(workerPath);
const workerText = workerBytes.toString('utf8');

if (workerText.includes('node:fs') || workerText.includes('node:path') || workerText.includes('node:assert')) {
  console.error('Error: browser worker bundle still references Node builtin modules.');
  process.exit(1);
}

const workerGzip = zlib.gzipSync(workerBytes, { level: 9 });
console.log(
  `Built docs/playground/worker.js (${(workerBytes.length / 1024).toFixed(1)} KiB raw, ${(workerGzip.length / 1024).toFixed(1)} KiB gzip)`
);

if (workerOnly) {
  process.exit(0);
}

// 2. Bundle UI script (presets + app controller).
const uiEntry = path.join(playgroundDir, 'ui', 'app.js');
if (fs.existsSync(uiEntry)) {
  const uiBuild = await Bun.build({
    entrypoints: [uiEntry],
    outdir: docsPlaygroundDir,
    naming: 'app.js',
    target: 'browser',
    format: 'esm',
    minify: true,
    sourcemap: 'none',
  });
  if (!uiBuild.success) {
    console.error('UI build failed:');
    for (const log of uiBuild.logs) console.error(log);
    process.exit(1);
  }
  const appBytes = fs.readFileSync(path.join(docsPlaygroundDir, 'app.js'));
  console.log(`Built docs/playground/app.js (${(appBytes.length / 1024).toFixed(1)} KiB)`);
}

// 3. Copy static HTML, CSS, and .nojekyll into docs/ (leaving docs/assets/ untouched).
const uiCss = path.join(playgroundDir, 'ui', 'style.css');
if (fs.existsSync(uiCss)) {
  fs.copyFileSync(uiCss, path.join(docsPlaygroundDir, 'style.css'));
  console.log('Copied docs/playground/style.css');
}

const uiHtml = path.join(playgroundDir, 'ui', 'index.html');
if (fs.existsSync(uiHtml)) {
  fs.copyFileSync(uiHtml, path.join(docsDir, 'index.html'));
  console.log('Copied docs/index.html');
}

const nojekyllPath = path.join(docsDir, '.nojekyll');
if (!fs.existsSync(nojekyllPath)) {
  fs.writeFileSync(nojekyllPath, '');
  console.log('Created docs/.nojekyll');
}
