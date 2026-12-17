// Convert the TS7 compiler harness's virtual files into a real, isolated
// project. One fixed checking mode is used across the suite. This intentionally
// does not try to reproduce the upstream matrix of targets and emit options.
import { createHash } from 'node:crypto';
import { readFileSync, readdirSync } from 'node:fs';
import { join } from 'node:path';
import { cases } from './corpus-inputs.mjs';

const options = new Set(['target', 'module', 'strict', 'noemit', 'declaration', 'outdir',
  'notypesandsymbols', 'traceresolution', 'noimplicitreferences']);

export function splitProject(text) {
  if (/[\u0000\uFFFD]/.test(text)) return null;
  const units = [];
  const paths = new Set();
  let rooted, last, lastOnly = false;
  for (const line of text.replace(/^\uFEFF/, '').split(/\r?\n/)) {
    const directive = /^\/\/[ \t\f]*@(\w+)[ \t\f]*:[ \t\f]*(.*)$/.exec(line);
    if (!directive) {
      // The compiler harness skips leading empty lines, but preserves
      // whitespace-only lines, triple-slash references and inline comments.
      if (last) last.text += (last.text ? '\n' : '') + line;
      else if (line.trim() && !line.trimStart().startsWith('//')) return null;
      continue;
    }
    const key = directive[1].toLowerCase();
    const value = directive[2].trim();
    if (key !== 'filename') {
      if (!options.has(key)) return null;
      if (key === 'noimplicitreferences') lastOnly = !!value;
      continue;
    }
    rooted ??= value.startsWith('/');
    if (rooted !== value.startsWith('/')) return null;
    const name = rooted ? value.slice(1) : value;
    // Keep virtual paths inside the scratch directory even on case-insensitive
    // file systems. Exclude package trees and projects with virtual configs.
    if (!/^(?:[\w@.-]+\/)*[\w.-]+\.ts$/.test(name)) return null;
    const path = name.toLowerCase();
    if (path.split('/').slice(0, -1).some(part =>
      part === '.' || part === '..' || part === 'node_modules' || part.endsWith('.ts'))) return null;
    if (paths.has(path)) return null;
    paths.add(path);
    last = { name, text: '' };
    units.push(last);
  }
  if (units.length < 2 || units.every(u => u.name.endsWith('.d.ts'))) return null;
  if (/(?:\bfrom\s*|\b(?:require|import)\s*\(?\s*|reference\s+path\s*=\s*)["']\//.test(text)) return null;
  // tsc/internal/testrunner/compiler_runner.go chooses the last file as the
  // sole root in these cases. Other files stay on disk for module resolution.
  const singleRoot = lastOnly || last.text.includes('require(') || /reference[ \t\n\r\f]path/.test(last.text);
  const files = singleRoot ? [last.name] : units.map(u => u.name);
  const compilerOptions = { strict: true, target: 'esnext', module: 'esnext',
    moduleResolution: 'bundler', types: [], skipLibCheck: true };
  return { units, config: JSON.stringify({ compilerOptions, files }) };
}

export function projectCases() {
  const names = readdirSync(cases, { recursive: true })
    .filter(name => /^(compiler|conformance)\/.+\.ts$/.test(name) && !name.endsWith('.d.ts'))
    .map(name => [createHash('sha256').update(name).digest('hex'), name]).sort();
  const projects = new Map();
  for (const [, name] of names) {
    const text = readFileSync(join(cases, name), 'utf8');
    if (!/@filename/i.test(text)) continue;
    const input = splitProject(text);
    if (input) projects.set(name, input);
  }
  return projects;
}
