import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';

export const sha256 = content => createHash('sha256').update(content).digest('hex');

export function hashInputs(files, read) {
  const hash = createHash('sha256');
  for (const file of files) {
    hash.update(JSON.stringify([file, sha256(read(file))]));
  }
  return hash.digest('hex');
}

export function hashFiles(dir, files) {
  return hashInputs(files, file => readFileSync(join(dir, file)));
}
