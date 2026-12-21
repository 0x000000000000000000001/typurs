// The reference host deliberately runs the pure algorithms without
// native memoization.
export const sameTypeRef = a => b => a === b;
export const reuseTypeFlag = input => compute => compute(input);
export const reuseTypeValue = input => compute => compute(input);
export const reuseMapKeyValue = defs => key => compute => compute(defs)(key);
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
export const markAliasCheck = _name => hit => hit;
export const markNearLimit = flag => flag;
export const reuseResolution = defs => input => resolve => resolve(defs)(input);
export const reuseMemberResolution = defs => name => input => resolve => resolve(defs)(name)(input);
export const reuseStep = defs => flags => path => input => compute =>
  compute(defs)(flags)(path)(input);
export const reuseExpansion = defs => _tag => input => _same => compute =>
  compute(defs)(input);
export const reuseComparison = defs => subject => input => _same => compare =>
  compare(defs)(subject)(input);
export const reuseRelation = defs => flags => src => dst => resolve => compute =>
  compute(resolve)(defs)(flags)(src)(dst);
export const reuseSubRelation = _defs => _flags => _src => _dst => _resolve => compute =>
  compute();
export const reuseScopedRelation = defs => flags => path => src => dst => compute =>
  compute(defs)(flags)(path)(src)(dst);
export const reuseSubScopedRelation = _defs => _flags => _path => _src => _dst => _evalFn => compute =>
  compute();
export const clearResolutions = () => {};
export const reportVerified = () => {};
export const captureMemoSnapshot = _u => null;
export const withMemoSnapshot = _snap => f => f(undefined);
