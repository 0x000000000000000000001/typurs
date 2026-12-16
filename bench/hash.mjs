import { createHash } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { join } from 'node:path';

export const sha256 = content => createHash('sha256').update(content).digest('hex');

export function hashFiles(dir, files) {
  const hash = createHash('sha256');
  for (const file of files) {
    hash.update(JSON.stringify([file, sha256(readFileSync(join(dir, file)))]));
  }
  return hash.digest('hex');
}
