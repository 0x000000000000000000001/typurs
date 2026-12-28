// The reference host deliberately runs the pure algorithms without
// native memoization.
export const sameTypeRef = a => b => a === b;
export const sameDefRef = a => b => a === b;
export const typePtrHash = _ty => 0;
export const hashStr = s => {
  let h = 2166136261;
  for (let i = 0; i < s.length; i++) h = Math.imul(h ^ s.charCodeAt(i), 16777619);
  return h | 0;
};
export const reuseTypeFlag = _site => input => compute => compute(input);
export const reuseTypeValue = input => compute => compute(input);
export const reuseTypeValueAt = _site => input => compute => compute(input);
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
export const markDefMissing = _defs => _k => out => out;
export const markDefMissingMaybe = _defs => _k => out => out;
export const markDefFoundWith = _defs => _k => _v => out => out;
export const markDefFoundMaybe = _defs => _k => _v => out => out;
export const markDefPeekMissing = _defs => _k => out => out;
export const markDefPeekFound = _defs => _k => _v => out => out;
export const markDefPeekMissingBool = _defs => _k => true;
export const markDefPeekFoundBool = _defs => _k => _v => false;
const dagDefsStack = [];
export const withDagDefs = eff => () => {
  dagDefsStack.push({ defs: new Map(), byOwner: new Map() });
  try { return eff(); }
  finally { dagDefsStack.pop(); }
};
export const publishDagDefsImpl = getKey => getVal => items => () => {
  if (!dagDefsStack.length || !items.length) return;
  const cur = dagDefsStack[dagDefsStack.length - 1];
  for (let i = 0; i < items.length; i++) {
    const k = getKey(items[i]), v = getVal(items[i]);
    cur.defs.set(k, v);
    const hash = k.lastIndexOf("#");
    if (hash >= 0) {
      let pos = k.indexOf(".", hash + 1);
      while (pos >= 0) {
        const owner = k.slice(0, pos), rest = k.slice(pos + 1);
        let m = cur.byOwner.get(owner);
        if (!m) { m = new Map(); cur.byOwner.set(owner, m); }
        m.set(rest, v);
        pos = k.indexOf(".", pos + 1);
      }
    }
  }
};
export const lookupDagDefImpl = nothing => just => key => {
  if (!dagDefsStack.length || !key.length || (key.charCodeAt(0) !== 35 && !key.startsWith("@base##"))) return nothing;
  const cur = dagDefsStack[dagDefsStack.length - 1];
  return cur.defs.has(key) ? just(cur.defs.get(key)) : nothing;
};
export const lookupDagMembersImpl = mk => owner => {
  if (!dagDefsStack.length || !owner.length || (owner.charCodeAt(0) !== 35 && !owner.startsWith("@base##"))) return [];
  const m = dagDefsStack[dagDefsStack.length - 1].byOwner.get(owner);
  if (!m) return [];
  const out = [];
  for (const [rest, v] of m.entries()) out.push(mk(rest)(v));
  return out;
};
export const lookupDefImpl = defs => k => miss => miss(defs)(k);
export const isObservingDefs = _tag => false;
export const observeDefKeyImpl = defs => k => miss => out => miss(defs)(k)(out);
export const lookupDefPeekImpl = defs => k => miss => miss(defs)(k);
export const memberDefImpl = defs => k => miss => miss(defs)(k);
export const reuseResolutionImpl = _x => defs => input => _hash => _eq => _veq => _mm => _mp => _sd => resolve =>
  resolve(defs)(input);
export const reuseMemberResolutionImpl = _x => _site => defs => name => input => r => _hash => _eq => _veq => _mm => _mp => _sd => resolve =>
  resolve(r)(defs)(name)(input);
export const reuseStepImpl = _x => _site => defs => flags => path => input => _hash => _eq => _veq => _mm => _mp => _sd => compute =>
  compute(defs)(flags)(path)(input);
export const reuseExpansionImpl = _x => defs => _tag => input => _m => _d => _p => _ty => _hash => _same => _veq => _mm => _mp => _sd => compute =>
  compute(defs)(input);
export const reuseComparisonImpl = _site => defs => subject => input => _m => _d => _p => _ty => _hs => _es => _hc => _same => compare =>
  compare(defs)(subject)(input);
export const reuseRelationImpl = _x => defs => flags => src => dst => _cmp => resolve => _hash => _eq => _mm => _mp => _sd => compute =>
  compute(resolve)(defs)(flags)(src)(dst);
export const reuseSubRelationImpl = _x => defs => flags => src => dst => _cmp => resolve => path => _hash => _eq => _mm => _mp => _sd => compute =>
  compute(resolve)(path)(defs)(flags)(src)(dst);
export const reuseScopedRelationImpl = _x => defs => flags => path => src => dst => _cmp => _hash => _eq => _mm => _mp => _sd => compute =>
  compute(defs)(flags)(path)(src)(dst);
export const reuseSubScopedRelationImpl = _x => defs => flags => _path => src => dst => _cmp => proj => resolve => subPath => _hash => _eq => _mm => _mp => _sd => compute =>
  compute(proj)(resolve)(subPath)(defs)(flags)(src)(dst);
export const clearResolutions = () => {};
export const trimFileMemo = () => {};
export const reportVerified = () => {};
export const captureMemoSnapshot = _u => null;
export const withMemoSnapshot = _snap => f => f(undefined);
export const withFileMemo = f => f(undefined);
