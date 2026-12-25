// The reference host deliberately runs the pure algorithms without
// native memoization.
export const sameTypeRef = a => b => a === b;
export const typePtrHash = _ty => 0;
export const hashStr = _s => 0;
export const reuseTypeFlag = _site => input => compute => compute(input);
export const reuseTypeValue = input => compute => compute(input);
export const reuseMapKeyObserved = _site => defs => key => _same => compute => compute(defs)(key);
const typeMemoStack = [];
export const withTypeMemo = body => {
  typeMemoStack.push(new Map());
  try { return body(); }
  finally { typeMemoStack.pop(); }
};
export const memoTypeInScope = ctx => input => compute => {
  const frame = typeMemoStack.length ? typeMemoStack[typeMemoStack.length - 1] : null;
  if (!frame) return compute(ctx)(input);
  if (frame.has(input)) return frame.get(input);
  const result = compute(ctx)(input);
  if (frame.size < 16384) frame.set(input, result);
  return result;
};
export const markAssumed = flag => flag;
export const markAssumedAt = _depth => flag => flag;
export const markAliasCheck = _name => hit => hit;
export const markNearLimit = flag => flag;
export const reuseResolutionImpl = defs => input => _hash => _eq => resolve =>
  resolve(defs)(input);
export const reuseMemberResolutionImpl = _site => defs => name => input => _hash => _eq => resolve =>
  resolve(defs)(name)(input);
export const reuseStepImpl = _site => defs => flags => path => input => _hash => _eq => compute =>
  compute(defs)(flags)(path)(input);
export const reuseExpansionImpl = defs => _tag => input => _m => _d => _p => _ty => _hash => _same => compute =>
  compute(defs)(input);
export const reuseComparisonImpl = _site => defs => subject => input => _m => _d => _p => _ty => _hs => _es => _hc => _same => compare =>
  compare(defs)(subject)(input);
export const reuseRelationImpl = defs => flags => src => dst => _cmp => resolve => _hash => _eq => compute =>
  compute(resolve)(defs)(flags)(src)(dst);
export const reuseSubRelationImpl = _defs => _flags => _src => _dst => _cmp => _hash => _eq => compute =>
  compute();
export const reuseScopedRelationImpl = defs => flags => path => src => dst => _cmp => _hash => _eq => compute =>
  compute(defs)(flags)(path)(src)(dst);
export const reuseSubScopedRelationImpl = _defs => _flags => _path => _src => _dst => _cmp => _hash => _eq => compute =>
  compute();
export const clearResolutions = () => {};
export const reportVerified = () => {};
export const captureMemoSnapshot = _u => null;
export const withMemoSnapshot = _snap => f => f(undefined);
