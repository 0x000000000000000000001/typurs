// Display live medians from the same correctness-gated runners as the reports.
import { execFileSync } from 'node:child_process';
import { readFileSync } from 'node:fs';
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

// Display stored medians only after the samples and tables have passed audit.
// This mode works in a standalone checkout with Node and no native toolchain.
async function recorded() {
  await import('../bench/verify.mjs');
  const read = name => JSON.parse(readFileSync(new URL('../bench/results/' + name + '.json', import.meta.url)));
  const { binaries, stats, tested, emission } = read('current/corpus');
  const count = n => n.toLocaleString('en-US');
  console.log(`\nRecorded run · typurs ${binaries.typurs.slice(0, 8)} · TypeScript 7 ${binaries.tsc.slice(0, 8)}`);
  console.log('\nMedian time in ms · lower is better');
  console.log(' '.repeat(40) + '        Series A          Series B');
  function group(label) {
    const header = ['typurs', 'TS7'].map(name => name.padStart(8)).join('');
    console.log('\n' + label.padEnd(40) + header + '  ' + header);
  }
  function show(label, reports) {
    const pair = report => {
      const { typurs, tsc } = report.minimal ?? report;
      return [typurs, tsc].map(r => r.medianMs.toFixed(2).padStart(8)).join('');
    };
    console.log(label.padEnd(40) + reports.map(pair).join('  '));
  }
  const both = name => [read(name), read(name + '-repeat')];
  // Mirror the README's ordering by each workload's smaller relative
  // gain. Include mixed results and slower runs in the same table.
  const npm = both('npm-sources');
  const rows = [
    ['500 reports · check + JS', both('current/emit-500')],
    ['35 enum modules · check + JS + .d.ts', both('current/upstream-enums')],
    ['35 linked modules · check', both('current/chain-35')],
    ['2,500 mapped properties · check', both('current/mapped-2500')],
    ['512 fields · conditional filter', both('current/filtered-512')],
    ['96 records · indexed reads', both('current/indexed-96')],
    ['20,000 points · check', both('current/single-20000')],
    ...npm[0].packages.map(pkg => [
      pkg.name + ' · check + JS + .d.ts',
      npm.map(run => run.packages.find(p => p.name === pkg.name)),
    ]),
  ];
  const slowerRatio = ([, reports]) => Math.max(...reports.map(report => {
    const { typurs, tsc } = report.minimal ?? report;
    return typurs.medianMs / tsc.medianMs;
  }));
  group('Minimal libraries · 10 runs per series');
  for (const [label, reports] of rows.sort((a, b) => slowerRatio(a) - slowerRatio(b))) show(label, reports);
  group('Default libraries · coverage varies');
  show('Credo Web · check + JS + .d.ts · 10 runs', both('credo-web'));
  show('Credo · check · 5 runs', both('credo-check'));
  const rss = read('credo-rss');
  const mib = name => {
    const peaks = rss.peakResidentBytes[name].toSorted((a, b) => a - b);
    return ((peaks[2] + peaks[3]) / (2 * 1048576)).toFixed(1);
  };
  console.log('\nCredo · peak resident memory in MiB · median of six checks');
  console.log(`Previous typurs ${mib('previous')} · typurs ${mib('typurs')} · TS7 ${mib('tsc')}`);

  console.log('\nCompatibility with TypeScript 7');
  console.log(`Matched status, codes and positions on ${count(stats.validMatch + stats.errorMatch)} of ${count(tested)} standalone files`);
  console.log(`Accepted ${count(stats.falseAccept)} files rejected by TS7 · rejected ${count(stats.falseReject)} valid files`);
  console.log(`Both rejected ${count(stats.differentDiagnostics)} more files with different diagnostics`);
  const { identical, normalized } = emission.counts;
  console.log(`Matched normalized JS for ${count(identical + normalized)} of ${count(stats.validMatch)} shared positive cases`);
  const { stats: multi, tested: total, emission: projectJS } = read('projects-current');
  console.log(`Matched ${count(multi.validMatch + multi.errorMatch)} of ${count(total)} multi-file projects · ${multi.falseAccept} false accepts · ${multi.falseReject} false rejects`);
  const js = projectJS.counts;
  console.log(`Matched all JS outputs for ${js.identical + js.normalized} of ${multi.validMatch} shared positive projects · ${js.unparsedReference} unparsed references`);
  const { counts: api } = read('declarations');
  const imports = api.markerOnly + api.identical + api.normalized + api.different + api.emptyExport;
  const pairs = imports + api.invalidDeclaration + api.invalidReference;
  console.log(`TS7 imported both declaration files on ${imports} of ${pairs} shared emissions · ${api.markerOnly} empty pairs`);
  const { counts: projects, consumers, values } = read('project-declarations');
  const valid = projects.markerOnly + projects.identical + projects.normalized + projects.different + projects.emptyExport;
  const shared = valid + projects.invalidReference + projects.invalidDeclaration + projects.differentPaths;
  console.log(`TS7 checked both declaration trees on ${valid} of ${shared} shared project emissions · ${projects.identical + projects.normalized} matching non-marker pairs`);
  console.log(`TS7 rechecked ${consumers.files} dependent files across ${consumers.projects} projects · ${consumers.passed} passed with both trees · ${consumers.referenceRejected} failed with the reference tree`);
  const compatible = values.filter(v => v.outcome === 'compatible').length;
  const compared = compatible + values.filter(v => v.outcome === 'different').length;
  console.log(`TS7 accepted value assignments both ways in ${compatible} of ${compared} comparable projects`);
}

console.log('PureScript → purust → native TypeScript compiler');
if (process.argv.length === 3 && process.argv[2] === '--recorded') {
  await recorded();
} else if (process.argv.length === 2) {
  console.log('Minimal libraries · median of 10 fresh processes');
  measure('500 synthetic report modules, checking and JavaScript emission', generated, '20', '10', '500', '--emit');
  measure('Conditional key filter on 512 fields, checking only', generated, '512', '10', '0', '--filtered');
  measure('2,500 mapped properties, checking only', generated, '2500', '10', '0', '--mapped');
  measure('Read both tables of 96 records, checking only', generated, '96', '10', '0', '--indexed');
  measure('35 generated enum modules from TypeScript, checking and emitting JS and declarations', upstream, '--bench', '10');
  measure('35 linked modules with 32 interfaces each, checking only', generated, '32', '10', '35', '--chain');
  measure('20,000 generated points in one file, checking only', generated, '20000', '10');
} else {
  throw new Error('Usage: node tools/showcase.mjs [--recorded]');
}
console.log('\nExperimental subset. See bench/RESULTS.md for compatibility and limitations.');
