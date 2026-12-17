const str = "\0\01\08\9\377\400\48\777\0008";
const emoji = "🐈\12\\07\xq\u{ffff_f}\u{}\u{110000}";
const join = 'start\
\5\8';
declare function tag(raw: TemplateStringsArray, ...values: unknown[]): string;
const plain = `\377${1}\x${2}\07`;
const nested = tag`\377${`\8${03}\9`}\u{}`;
const interpolation = tag`\9${"\8"}\x`;
type Key = `\6${string}\u{2`;
type Unit = `\8`;
enum States { Escaped = `\17` }
const overlap = "\x\8\u{110000\7\u{a\9";
