// Both corpus probes use the same path order and source filters.
import { createHash } from 'node:crypto';
import { readdirSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { checkout } from './reference.mjs';

export const cases = join(checkout, 'tsc/testdata/tests/cases');

function standalone(name) {
  if (!/^(compiler|conformance)\/.+\.ts$/.test(name) || name.endsWith('.d.ts')) return false;
  const source = readFileSync(join(cases, name), 'utf8');
  if (/\/\/\/\s*<|\b(?:import|require)\b|\bfrom\s+["']|\u0000|\uFFFD/.test(source)) return false;
  for (const [, flag] of source.matchAll(/\/\/\s*@([^\r\n]*)/g)) {
    if (!/^(target:\s*(es6|es2015|esnext)|(strict|noEmit):\s*true)$/i.test(flag.trim())) return false;
  }
  return true;
}

export function standaloneFiles() {
  const hash = data => createHash('sha256').update(data).digest('hex');
  return readdirSync(cases, { recursive: true }).filter(standalone)
    .map(name => [hash(name), name]).sort().map(([, name]) => name);
}
