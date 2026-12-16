import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.argv[2] || process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const flags = process.argv[2] ? ['--ignoreConfig', '--pretty', 'false', '--strict',
  '--target', 'esnext', '--module', 'esnext', '--moduleDetection', 'force', '--skipLibCheck'] : [];
const cwd = mkdtempSync(join(tmpdir(), 'typurs-regexp-'));
const raw = String.raw;

function check(source, expected, ...args) {
  writeFileSync(join(cwd, 'case.ts'), source);
  const proc = spawnSync(cli, [...flags, ...args, 'case.ts'], { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(proc.error);
  assert.equal(proc.signal, null);
  const output = (proc.stdout + proc.stderr).trim();
  assert.equal(proc.status, expected.length ? (args.includes('--noEmitOnError') && !args.includes('--noEmit') ? 1 : 2) : 0, output || source);
  const diagnostics = output ? output.split(/\r?\n/).map(line => {
    const m = /^case\.ts\((\d+),(\d+)\): error TS(\d+): /.exec(line);
    assert.ok(m, line);
    return m.slice(1).map(Number);
  }) : [];
  assert.deepEqual(diagnostics, expected, source);
}

try {
  const valid = [
    'const ratio = 60 / 5 / 2;',
    'const fake = "/a/gg"; // /z{9,3}/',
    'const r: RegExp = /[/]/gi;',
    'const t = `x${/abc/i.test(fake)}`;',
    raw`/a{3,100}?b{4,}c{02,2}/;`,
    raw`/a{18446744073709551615,18446744073709551616}/;`,
    raw`/(?:a|b)+?(?=z)(?<!y)/u;`,
    raw`/(?i-ms:\w+)(?-i:XYZ)/dgimsuy;`,
    raw`/\k<π>\1(?<\u03c0>.)/u;`,
    raw`/(?<\u{10400}>x)\k<\uD801\uDC00>/;`,
    raw`/(?:(?<a>x)|(?<\u0061>y))\k<a>/u;`,
    raw`/[𝘈-𝘡][\uD835\uDE08-\uD835\uDE21]/u;`,
    raw`/[[a-z]--[aeiou]][\q{ab|cd}][?&]/v;`,
    raw`/[\p{Script=Greek}&&\p{Letter}]\p{RGI_Emoji}/v;`,
    raw`/\x2f\cA\-\q\c\k\p[\s-a]a{,2}{}](?=x)*/;`, // Annex B
  ].join('\n');
  check(valid, [], '--noEmitOnError');
  assert.ok(readFileSync(join(cwd, 'case.js'), 'utf8').includes(raw`/(?:(?<a>x)|(?<\u0061>y))\k<a>/u;`));
  rmSync(join(cwd, 'case.js'));

  // Each pair gives a one-based UTF-16 column within the literal and a TS code.
  const cases = [
    ['/k/𝘨gguv', [4, 1499], [7, 1500], [9, 1502]],
    ['/(?i-g:a)/', [6, 1509]],
    ['/(?i-i:a)/', [6, 1500]],
    ['/(?-:a)/', [4, 1504]],
    ['/(?i)/', [5, 1005]],
    ['/a{02,1}/', [4, 1506]],
    ['/x{,3}/u', [4, 1505]],
    ['/a{3,1/u', [4, 1506], [7, 1005]],
    ['/{1}??/', [2, 1507], [6, 1507]],
    ['/a{18446744073709551616,18446744073709551615}/', [4, 1506]],
    [raw`/\b+^?/u`, [4, 1507], [6, 1507]],
    ['/(?=a)+/u', [7, 1507]],
    ['/a)/', [3, 1508]],
    ['/((a)/', [6, 1005]],
    ['/a{}/u', [3, 1508], [4, 1508]],
    ['/(?:(?<a>a)|b)(?<a>c)/', [18, 1515]],
    [raw`/(?<\u{3C0}>x)(?<π>c)/u`, [18, 1515]],
    [raw`/(?<π>x)\k<Pi>/u`, [12, 1532]],
    ['/(?<1>y)/u', [5, 1514]],
    [raw`/\1/u`, [3, 1534]],
    [raw`/\2(?<a>y)/u`, [3, 1533]],
    ['/[𝘡-𝘈]/u', [3, 1517]],
    ['/[𝘈-𝘡]/', [3, 1517]],
    [raw`/[\u{1D621}-\u{1D608}]/v`, [3, 1517]],
    [raw`/[a-\s]/u`, [5, 1516]],
    [raw`/\u{110000}/u`, [5, 1198]],
    [raw`/\u{1f60a}/`, [2, 1538]],
    [raw`/\c\p\q/u`, [2, 1512], [4, 1531], [6, 1535]],
    [raw`/\xQ/u`, [4, 1125]],
    [raw`/\u{12X}/u`, [7, 1199], [8, 1508]],
    [raw`/[\9]/`, [3, 1537]],
    [raw`/\01/u`, [2, 1487]],
    [raw`/[^\q{ab}]/v`, [4, 1518]],
    ['/[a&&b--c]/v', [7, 1519]],
    ['/[a&&]/v', [6, 1520]],
    ['/[a&&bc]/v', [7, 1005]],
    [raw`/\p{gc=invalid}/u`, [8, 1526]],
    [raw`/\p{digit}/`, [2, 1530]],
    [raw`/\p{Foo}/u`, [5, 1529]],
  ];
  const prefix = '/* 🦀 */ ';
  const invalid = cases.map(([pattern]) => prefix + pattern + ';').join('\r\n');
  const expected = cases.flatMap(([, ...issues], i) => issues.map(([column, code]) => [i + 1, column + prefix.length, code]));
  check(invalid, expected, '--noEmitOnError');
  assert.ok(!existsSync(join(cwd, 'case.js')));
  check(invalid, [], '--noCheck', '--noEmit');
  check('const n: number = "bad"; /x/gg; /y/zz;', [[1, 7, 2322], [1, 30, 1500], [1, 36, 1499], [1, 37, 1499]], '--noEmit');
  check('const t = `x${/é/gg.test("s")}`;', [[1, 19, 1500]], '--noEmit');
  check('const r = /[x/;', [[1, 11, 1161]], '--noCheck', '--noEmit');
  console.log('Regular expression syntax, UTF-16 positions, multiple diagnostics and emission passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
