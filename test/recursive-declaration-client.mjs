import assert from 'node:assert/strict';
import { copyFileSync, mkdtempSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { check, checkout, verifyCheckout } from '../tools/reference.mjs';

// The upstream file exports only types, so comparing exported values
// cannot detect a change to the path depth or the expanded property type.
const cli = resolve(process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url)));
const reference = resolve(process.argv[2]);
const args = ['--ignoreConfig', '--pretty', 'false', '--strict', '--module', 'esnext',
  '--moduleDetection', 'force', '--skipLibCheck', '--target', 'esnext'];
const api = join(checkout, 'tsc/testdata/tests/cases/compiler/recursiveConditionalCrash3.ts');
const client = `import type { CanBeExpanded, KeysCanBeExpanded, Expand } from "./api.js";
type User = { id: string; role: CanBeExpanded<Role> };
type Role = { id: string; user: CanBeExpanded<User> };
type Data = { user: CanBeExpanded<User> };
`;
verifyCheckout();
const cwd = mkdtempSync(join(tmpdir(), 'typurs-recursive-client-'));
try {
  copyFileSync(api, join(cwd, 'api.ts'));
  for (const [compiler, out] of [[reference, 'ts7'], [cli, 'typurs']]) {
    const emit = [...args, '--declaration', '--emitDeclarationOnly', '--noEmitOnError', '--outDir', out];
    assert.deepEqual(check({ path: compiler, args: emit }, cwd, 'api.ts').result, { status: 0, diagnostics: [] });
    const dir = join(cwd, out);
    const consume = body => {
      writeFileSync(join(dir, 'use.ts'), client + body);
      const read = path => check({ path, args: [...args, '--noEmit'] }, dir, 'use.ts').result;
      const expected = read(reference);
      assert.deepEqual(read(cli), expected, `Reading ${out}/api.d.ts\n${body}`);
      return expected;
    };
    assert.deepEqual(consume(`const path: KeysCanBeExpanded<Data> = "user.role.user.role";
declare const expanded: Expand<Data, "user.role.user.role">;
const text: string = expanded.user.role.user.role;
`), { status: 0, diagnostics: [] }, out);
    assert.deepEqual(consume(`const path: KeysCanBeExpanded<Data> = "user.role.user.role.user";
declare const expanded: Expand<Data, "user.role.user.role">;
const n: number = expanded.user.role.user.role;
`), { status: 2, diagnostics: ['use.ts(5,7) TS2820', 'use.ts(7,7) TS2322'] }, out);
    assert.deepEqual(consume(`declare const partial: Expand<Data, "user.role">;
const text: string = partial.user.role.user;
const n: number = partial.user.role.user;
declare const deep: Expand<Data, "user.role.user.role", 5>;
const more: string = deep.user.role.user.role.user;
const wrong: number = deep.user.role.user.role.user;
`), { status: 2, diagnostics: ['use.ts(10,7) TS2322', 'use.ts(7,7) TS2322'] }, out);
  }
  console.log('Both readers matched the recursive path and expansion checks against both declaration files');
} finally {
  rmSync(cwd, { force: true, recursive: true });
}
