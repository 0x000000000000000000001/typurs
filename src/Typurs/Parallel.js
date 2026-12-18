// The reference host deliberately runs the pure algorithms without
// worker threads.
export const parallelism = () => 1;
export const traceWorkers = _count => () => {};
export const tryParallel = _run => _batches => () => [];
export const parTraverse = f => xs => () => xs.map(x => f(x)());
export const parExplore = init => keyOf => step => nextOf => mergeStates => seeds => () => {
  if (seeds.length === 0) return [];
  const state = init();
  const seen = new Set();
  const queue = [];
  for (const item of seeds) {
    const k = keyOf(item);
    if (!seen.has(k)) {
      seen.add(k);
      queue.push(item);
    }
  }
  const results = [];
  for (let i = 0; i < queue.length; i++) {
    const res = step(state)(queue[i])();
    results.push(res);
    const more = nextOf(res);
    for (const item of more) {
      const k = keyOf(item);
      if (!seen.has(k)) {
        seen.add(k);
        queue.push(item);
      }
    }
  }
  mergeStates([state])();
  return results;
};
