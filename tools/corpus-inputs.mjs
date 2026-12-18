// Both corpus probes use the same path order and source filters.
import { createHash } from 'node:crypto';
import { readdirSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { checkout } from './reference.mjs';

export const cases = join(checkout, 'tsc/testdata/tests/cases');

// Keep the declaration-only cohort separate from the historical suite.
// Both modes use the same normalized ESNext target and strict settings.
export function standaloneSource(source, explicitDeclaration = false) {
  let requested = false;
  if (/\/\/\/\s*<|\b(?:import|require)\b|\bfrom\s+["']|\u0000|\uFFFD/.test(source)) return false;
  for (const [, flag] of source.matchAll(/\/\/\s*@([^\r\n]*)/g)) {
    if (/^declaration:\s*true$/i.test(flag.trim())) {
      requested = true;
      continue;
    }
    if (!/^(target:\s*(es6|es2015|esnext)|(strict|noEmit):\s*true)$/i.test(flag.trim())) return false;
  }
  return requested === explicitDeclaration;
}

export function standaloneFiles({ explicitDeclaration = false } = {}) {
  function standalone(name) {
    if (!/^(compiler|conformance)\/.+\.ts$/.test(name) || name.endsWith('.d.ts')) return false;
    return standaloneSource(readFileSync(join(cases, name), 'utf8'), explicitDeclaration);
  }
  const hash = data => createHash('sha256').update(data).digest('hex');
  return readdirSync(cases, { recursive: true }).filter(standalone)
    .map(name => [hash(name), name]).sort().map(([, name]) => name);
}
