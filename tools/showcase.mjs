// Display live medians from the same correctness-gated runners as the reports.
import { execFileSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const generated = fileURLToPath(new URL('../bench/check.mjs', import.meta.url));
const upstream = fileURLToPath(new URL('./upstream-enums.mjs', import.meta.url));
function measure(label, runner, ...args) {
  const report = JSON.parse(execFileSync(process.execPath, [runner, ...args], { encoding: 'utf8' }));
  const { typurs, tsc, outputs } = report.minimal ?? report;
  const delta = 100 * (typurs.medianMs / tsc.medianMs - 1);
  console.log('\n' + label);
  console.log(`  Typurs         ${typurs.medianMs.toFixed(2)} ms`);
  console.log(`  TypeScript 7   ${tsc.medianMs.toFixed(2)} ms`);
  console.log(`  Typurs took ${Math.abs(delta).toFixed(1)}% ${delta < 0 ? 'less' : 'more'} time`);
  if (report.verifiedMembers) {
    console.log(`  Verified ${report.verifiedMembers} members at runtime and in both declaration sets`);
  } else if (outputs) {
    console.log(`  Verified ${outputs.files} JavaScript files and ${outputs.verifiedExports} exported results`);
  }
}
console.log('PureScript → purust → native TypeScript compiler');
console.log('Minimal libraries · median of 10 fresh processes');
measure('35 generated enum modules from TypeScript, checking and emitting JS and declarations', upstream, '--bench', '10');
measure('500 synthetic report modules, checking and JavaScript emission', generated, '20', '10', '500', '--emit');
measure('35 linked modules with 32 interfaces each, checking only', generated, '32', '10', '35', '--chain');
measure('20,000 generated points in one file, checking only', generated, '20000', '10');
console.log('\nExperimental subset. See bench/RESULTS.md for compatibility and limitations.');
