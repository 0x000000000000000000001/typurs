// Browser-only phase timing accumulator injected around Scanner, Parser, Emit, and Declarations.
// Re-entrancy guards ensure nested calls never double-count.

const now = () =>
  typeof performance !== 'undefined' && typeof performance.now === 'function'
    ? performance.now()
    : Date.now();

let parseMs = 0;
let emitMs = 0;
let parseDepth = 0;
let emitDepth = 0;

export function resetTimings() {
  parseMs = 0;
  emitMs = 0;
  parseDepth = 0;
  emitDepth = 0;
}

export function readTimings(totalMs) {
  const parse = Math.max(0, parseMs);
  const emit = Math.max(0, emitMs);
  const total = Math.max(totalMs, parse + emit);
  const check = Math.max(0, total - parse - emit);
  return {
    parse: roundMs(parse),
    check: roundMs(check),
    emit: roundMs(emit),
    total: roundMs(total),
  };
}

function roundMs(value) {
  return Math.round(value * 100) / 100;
}

export function timeParse(fn) {
  const enter = parseDepth === 0;
  parseDepth++;
  const t0 = enter ? now() : 0;
  try {
    return fn();
  } finally {
    parseDepth--;
    if (enter) parseMs += now() - t0;
  }
}

export function timeEmit(fn) {
  const enter = emitDepth === 0;
  emitDepth++;
  const t0 = enter ? now() : 0;
  try {
    return fn();
  } finally {
    emitDepth--;
    if (enter) emitMs += now() - t0;
  }
}

// Wrap a curried PureScript function of exact arity `arity` so timing measures
// the final application that actually performs the computation.
export function wrapCurried(arity, timer, fn) {
  if (typeof fn !== 'function') return fn;
  const apply = (target, remaining) => {
    if (remaining === 1) {
      return arg => timer(() => target(arg));
    }
    return arg => apply(target(arg), remaining - 1);
  };
  return apply(fn, arity);
}
