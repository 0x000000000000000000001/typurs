export function summary(samplesMs) {
  const sorted = samplesMs.toSorted((a, b) => a - b);
  const mid = Math.floor(sorted.length / 2);
  return {
    medianMs: (sorted[mid] + sorted[sorted.length - 1 - mid]) / 2,
    minMs: sorted[0], maxMs: sorted.at(-1), samplesMs,
  };
}
