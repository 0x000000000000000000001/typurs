// The reference host deliberately runs the pure algorithms without
// worker threads.
export const parallelism = () => 1;
export const traceWorkers = _count => () => {};
export const tracePhase = label => () => {
  if (typeof process !== "undefined" && process.env && process.env.TYPURS_TRACE_PHASES === "1") {
    process.stderr.write(`[phase] ${label}\n`);
  }
};
export const traceSpan = _label => eff => eff;
export const delayEffect = f => () => f(undefined);
export const parTraverse = f => xs => () => xs.map(x => f(x)());
export const parBothImpl = mk => effA => effB => () => {
  const a = effA();
  const b = effB();
  return mk(a)(b);
};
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
export const parDag = items => deps => _priorities => run => () => {
  const n = items.length;
  if (n === 0) return [];
  const indeg = new Int32Array(n);
  const dependents = Array.from({ length: n }, () => []);
  for (let i = 0; i < n; i++) {
    const ds = deps[i];
    indeg[i] = ds.length;
    for (let j = 0; j < ds.length; j++) {
      dependents[ds[j]].push(i);
    }
  }
  const ready = [];
  for (let i = 0; i < n; i++) {
    if (indeg[i] === 0) ready.push(i);
  }
  const out = new Array(n);
  for (let head = 0; head < ready.length; head++) {
    const i = ready[head];
    const ds = deps[i];
    const depVals = new Array(ds.length);
    for (let j = 0; j < ds.length; j++) depVals[j] = out[ds[j]];
    out[i] = run(items[i])(depVals)();
    const nexts = dependents[i];
    for (let j = 0; j < nexts.length; j++) {
      const u = nexts[j];
      indeg[u]--;
      if (indeg[u] === 0) ready.push(u);
    }
  }
  return out;
};
export const parDagForkImpl = items => deps => _priorities => run => forkOf => _taskWeight => runTask => mergeOf => () => {
  const n = items.length;
  if (n === 0) return [];
  const indeg = new Int32Array(n);
  const dependents = Array.from({ length: n }, () => []);
  for (let i = 0; i < n; i++) {
    const ds = deps[i];
    indeg[i] = ds.length;
    for (let j = 0; j < ds.length; j++) {
      dependents[ds[j]].push(i);
    }
  }
  const ready = [];
  for (let i = 0; i < n; i++) {
    if (indeg[i] === 0) ready.push(i);
  }
  const out = new Array(n);
  const sideAll = new Array(n);
  for (let head = 0; head < ready.length; head++) {
    const i = ready[head];
    const ds = deps[i];
    const depVals = new Array(ds.length);
    for (let j = 0; j < ds.length; j++) depVals[j] = out[ds[j]];
    const val = run(items[i])(depVals)();
    out[i] = val;
    const tasks = forkOf(val);
    if (tasks.length > 0) {
      const svals = new Array(tasks.length);
      for (let t = 0; t < tasks.length; t++) svals[t] = runTask(tasks[t]);
      sideAll[i] = svals;
    }
    const nexts = dependents[i];
    for (let j = 0; j < nexts.length; j++) {
      const u = nexts[j];
      indeg[u]--;
      if (indeg[u] === 0) ready.push(u);
    }
  }
  for (let i = 0; i < n; i++) {
    if (sideAll[i]) out[i] = mergeOf(out[i])(sideAll[i]);
  }
  return out;
};
export const withPrefetch = compute => body => () => {
  const pool = { compute, cache: new Map() };
  try {
    return body(pool)();
  } finally {
    pool.cache.clear();
  }
};
export const prefetchSubmit = _pool => _key => () => {};
export const prefetchAwait = pool => key => () => {
  if (pool.cache.has(key)) return pool.cache.get(key);
  const v = pool.compute(key);
  pool.cache.set(key, v);
  return v;
};
