import assert from 'node:assert/strict';
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = process.argv[2] && resolve(process.argv[2]);
const cwd = mkdtempSync(join(tmpdir(), 'typurs-components-'));
const write = (name, source) => writeFileSync(join(cwd, name), source);
const read = name => readFileSync(join(cwd, name), 'utf8');
const options = ['--strict', '--module', 'esnext', '--target', 'esnext', '--moduleDetection', 'legacy'];

function run(bin, args, expected = []) {
  const cmd = spawnSync(bin, args, { cwd, encoding: 'utf8', timeout: 10000 });
  assert.ifError(cmd.error);
  const text = cmd.stdout + cmd.stderr;
  assert.equal(cmd.status, expected.length ? 2 : 0, text);
  const diagnostics = [...text.matchAll(/\((\d+),(\d+)\): error TS(\d+):/g)].map(m => m.slice(1).map(Number));
  assert.deepEqual(diagnostics, expected, text);
}

try {
  write('button.mts', `interface Options<Key extends string = string> {
  label: Key;
  disabled?: boolean;
  onClick: (key: Key) => void;
}
function attach<T, P = {}>(render: (p: P, r: { current: T | null }) => string):
    (p: P & { focus?: { current: T | null } }) => string {
  return p => render(p, p.focus ?? { current: null });
}
function draw<T extends string>({ label }: Options<T>, ref: { current: HTMLButtonElement | null }) {
  return label;
}
export const Button = attach(draw);
`);
  write('story.mts', `import { Button } from "./button.mjs";
type Args<T> = T extends (props: infer P) => any ? P : never;
type Story<T> = ((p: Args<T>) => string) & { defaults?: Partial<Args<T>> };
export const Preview: Story<typeof Button> = args => args.label;
Preview.defaults = { disabled: true };
`);
  const compilers = reference ? [cli, reference] : [cli];
  for (const compiler of compilers) {
    const out = compiler === cli ? 'lib' : 'reference';
    run(compiler, [...options, '-d', '--rootDir', '.', '--outDir', out, 'story.mts', 'button.mts']);
    const declaration = read(out + '/button.d.mts');
    assert.match(declaration, /interface Options/);
    assert.match(declaration, /<T extends string>\(p: \(?Options<T> &/);
    assert.match(declaration, /HTMLButtonElement/);
    assert.match(read(out + '/story.d.mts'), /Story<typeof Button>/);
    if (compiler === cli) {
      write('run.mjs', `import { Button } from "./lib/button.mjs";
import { Preview } from "./lib/story.mjs";
if (Button({label: "go"}) !== "go" || Preview({label: "run"}) !== "run" || !Preview.defaults.disabled) throw Error();
`);
      run(process.execPath, ['run.mjs']);
    }

    // Only the emitted declarations are visible beneath this path.
    write('consumer.mts', `import { Button } from "./${out}/button.mjs"
import { Preview } from "./${out}/story.mjs"
declare const button: HTMLButtonElement;
const key: string = Button<"id">({label:"id", onClick: (name) => {const same:"id"=name}, focus:{current:button}});
const title: string = Preview({label: "app", onClick: k => k.trim()});
Preview.defaults = { label: "x", disabled: false };
const bad: number = title;
Button<"id">({label:"oops",onClick:()=>{}});
Preview.defaults = {label: true};
Preview.defaults = {missing: "x"};
Preview({label: 1, onClick:()=>{}});
Button<123>({label:123, onClick:()=>{}});
`);
    for (const check of compilers) {
      run(check, [...options, '--noEmit', 'consumer.mts'], [
        [7, 7, 2322], [8, 15, 2322], [9, 21, 2322], [10, 21, 2353], [11, 10, 2322], [12, 8, 2344]
      ]);
    }
  }
  console.log('Generic components, assigned arrow properties and declaration consumers passed');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
