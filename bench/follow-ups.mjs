import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
import { summary } from './stats.mjs';

const json = name => JSON.parse(readFileSync(new URL('./results/' + name + '.json', import.meta.url)));

// Match the original inputs, flags, correctness checks and outputs.
// For a new release, the caller supplies the expected binary hashes.
export function repeat(file, original, binaries = original.binaries) {
  const report = json(file);
  const groups = r => r.packages ?? (r.minimal ? [r.minimal, r.defaultLib] : [r]);
  const reference = groups(original);
  const comparable = structuredClone(report);
  for (const [i, group] of groups(comparable).entries()) {
    for (const tool of ['typurs', 'tsc']) {
      const { args, ...values } = group[tool];
      assert.deepEqual(args, reference[i][tool].args);
      assert.equal(values.samplesMs.length, original.rounds);
      assert.ok(values.samplesMs.every(n => Number.isFinite(n) && n > 0));
      assert.deepEqual(values, summary(values.samplesMs));
      group[tool] = reference[i][tool];
    }
  }
  assert.deepEqual(comparable, { ...original, binaries }, file);
  return { file, report };
}

const originals = { npm: json('npm-sources'), emit: json('current/emit-500') };
export const followUps = [1, 2, 3, 4, 5, 6, 7, 8].map(index => ({
  index,
  npm: repeat('repeats/npm-sources-' + index, originals.npm),
  emit: repeat('repeats/emit-500-' + index, originals.emit),
}));
