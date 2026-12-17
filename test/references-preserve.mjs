import assert from 'node:assert/strict'
import { spawnSync } from 'node:child_process'
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs'
import { tmpdir } from 'node:os'
import { join, resolve } from 'node:path'
import { fileURLToPath } from 'node:url'

const typurs = process.env.TYPURS || fileURLToPath(new URL('../bin/typurs', import.meta.url))
for (const tool of [typurs, ...process.argv.slice(2)]) {
  for (const relocate of [false, true]) {
    const cwd = mkdtempSync(join(tmpdir(), 'typurs-preserve-'))
    try {
      mkdirSync(join(cwd, 'src'))
      mkdirSync(join(cwd, 'node_modules/@types/alpha'), { recursive: true })
      writeFileSync(join(cwd, 'node_modules/@types/alpha/index.d.ts'), 'interface Alpha {}')
      writeFileSync(join(cwd, 'src/local.d.ts'), 'interface Local {}')
      writeFileSync(join(cwd, 'src/dep.ts'), 'export const value = 5')
      writeFileSync(join(cwd, 'src/main.ts'), `/// <reference lib="es2017" preserve="true" />
/// <reference types="alpha" resolution-mode="import" preserve="true" />
///<reference path="./local.d.ts" preserve="true"/>
/// <reference path="dep.ts" preserve="true" />
/// <reference lib="es2018" />
/// <reference lib="es2019" preserve="false" />
export const result = 5
`)
      const result = spawnSync(resolve(tool), ['--ignoreConfig', '--declaration', '--emitDeclarationOnly',
        '--target', 'esnext', '--module', 'esnext', ...(relocate ? ['--outDir', 'out', '--rootDir', '.'] : []),
        'src/main.ts'], { cwd, encoding: 'utf8' })
      assert.equal(result.status, 0, result.stdout + result.stderr)
      const lines = readFileSync(join(cwd, relocate ? 'out' : '.', 'src/main.d.ts'), 'utf8').trim().split(/\r?\n/)
      assert.deepEqual(lines.slice(0, -1), [
        `/// <reference path="${relocate ? '../../src/' : ''}local.d.ts" preserve="true" />`,
        '/// <reference path="dep.d.ts" preserve="true" />',
        '/// <reference types="alpha" resolution-mode="import" preserve="true" />',
        '/// <reference lib="es2017" preserve="true" />',
      ])
    } finally {
      rmSync(cwd, { force: true, recursive: true })
    }
  }
}
