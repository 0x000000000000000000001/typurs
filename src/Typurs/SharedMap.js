// Single-threaded JS reference host implementation of SharedMap.
export const newSharedMap = () => new Map();
export const freezeShared = m => () => m;
export const lookupSharedImpl = nothing => just => m => k => () =>
  m.has(k) ? just(m.get(k)) : nothing;
export const insertShared = m => k => value => () => {
  if (m.has(k)) return m.get(k);
  m.set(k, value);
  return value;
};
export const beginSharedImpl = lookupSharedImpl;
export const finishShared = insertShared;
