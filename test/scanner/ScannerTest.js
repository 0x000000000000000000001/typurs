import assert from 'node:assert/strict';
export const check = label => ok => () => assert.ok(ok, label);
export const repeated = n => 'x'.repeat(n);
