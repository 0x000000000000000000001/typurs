// The reference host deliberately runs the pure algorithms without
// native memoization.
export const reuseResolution = defs => input => resolve => resolve(defs)(input);
export const reuseExpansion = defs => _tag => input => _same => compute =>
  compute(defs)(input);
export const reuseComparison = defs => subject => input => _same => compare =>
  compare(defs)(subject)(input);
export const reuseRelation = defs => flags => src => dst => resolve => compute =>
  compute(resolve)(defs)(flags)(src)(dst);
export const clearResolutions = () => {};
