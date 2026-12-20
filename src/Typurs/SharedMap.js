// Single-threaded JS reference host implementation of SharedMap.
export const newSharedMap = () => new Map();
export const freezeShared = m => () => m;
export const lookupShared = m => k => () =>
  m.has(k) ? { found: true, value: m.get(k) } : { found: false, value: undefined };
export const insertShared = m => k => value => () => {
  if (m.has(k)) return m.get(k);
  m.set(k, value);
  return value;
};
export const beginShared = lookupShared;
export const finishShared = insertShared;
