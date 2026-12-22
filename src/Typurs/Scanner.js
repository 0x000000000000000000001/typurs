// JavaScript strings are already indexed in UTF-16 code units. The same
// PureScript scanner drives both hosts and owns every lexical decision.
const newline = /[\r\n\u2028\u2029]/;
export const newBuilder = text => {
  const lines = [0];
  for (const match of text.matchAll(/\r\n|[\r\n\u2028\u2029]/g)) {
    lines.push(match.index + match[0].length);
  }
  return { text, lines, tokens: [], length: 0, regexes: [], marked: 0,
    error: 0, eof: text.length, trailing: lines.length > 1, escaped: false };
};

export const builderSource = b => ({
  text: b.text, lines: b.lines, tokens: [], length: 0, regexes: [], marked: 0,
  error: 0, eof: b.eof, trailing: b.trailing, escaped: false,
});
const gap = (s, at) => newline.test(s.text.slice(s.tokens[s.length - 1]?.end ?? 0, at));
export const pushToken = b => start => end => tag => {
  b.tokens.push({ start, end, tag, lineBreak: gap(b, start) });
  b.length += 1;
  b.trailing = end < b.lines.at(-1);
  if (tag === 10) b.escaped = true;
  return b;
};
export const pushRegex = b => {
  b.regexes.push(b.length);
  b.marked += 1;
  return b;
};
export const stopBuilder = b => at => error => {
  const eof = Math.min(at, b.text.length);
  b.error = error;
  b.eof = eof;
  b.trailing = gap(b, eof);
  return b;
};
export const freezeBuilder = b => b;
export const builderCount = b => b.length;
export const builderTag = b => i => (i >= 0 && i < b.length ? b.tokens[i].tag : 0);
export const builderTokenText = b => i => (i >= 0 && i < b.length ? b.text.slice(b.tokens[i].start, b.tokens[i].end) : '');
export const regexAt = s => i => i >= 0 && i < s.marked ? s.regexes[i] : -1;
const token = (s, i) => i < s.length ? s.tokens[i] : undefined;
export const shareStream = s => s;
export const count = s => s.length;
export const start = s => i => token(s, i)?.start ?? s.eof;
export const end = s => i => token(s, i)?.end ?? s.eof;
export const tokenTag = s => i => token(s, i)?.tag ?? 0;
export const tokenText = s => i => s.text.slice(start(s)(i), end(s)(i));
export const tokenEquals = s => i => expected => tokenText(s)(i) === expected;
export const containsAny = s => needles => {
  for (let i = 0; i < needles.length; i++) {
    if (s.text.includes(needles[i])) return true;
  }
  return false;
};
export const hasLineBreak = s => i => token(s, i)?.lineBreak ?? s.trailing;
export const hasEscaped = s => s.escaped;
export const issueCode = s => s.error;
export const size = s => s.text.length;
export const unitAt = s => i => s.text[i] ?? '\0';
export const slice = s => lo => hi => s.text.slice(Math.max(0, lo), Math.max(0, hi));
export const codePoint = s => i => {
  const cp = s.text.codePointAt(i);
  return cp === undefined || (cp >= 0xd800 && cp <= 0xdfff) ? -1 : cp;
};
export const lineStart = s => line => s.lines[line] ?? -1;
export const positionAt = s => offset => {
  let lo = 1, hi = s.lines.length;
  while (lo < hi) {
    const mid = Math.floor((lo + hi) / 2);
    if (s.lines[mid] <= offset) lo = mid + 1;
    else hi = mid;
  }
  return lo + ',' + (offset - s.lines[lo - 1] + 1);
};
