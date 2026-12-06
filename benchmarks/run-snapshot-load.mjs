// node --expose-gc benchmarks/run-snapshot-load.mjs IMAGE [SAMPLES] [APPLICATION]
// Read the complete distribution artifact before timing. A compressed input
// includes decompression in the measured public loader path.
import assert from 'node:assert/strict';
import {createHash} from 'node:crypto';
import {readFile} from 'node:fs/promises';
import {loadMiricl} from '../scripts/miricl-loader.mjs';

const [path, count = '6', application = 'miriclj'] = process.argv.slice(2);
const runs = Number(count);
if (!path || !Number.isSafeInteger(runs) || runs < 1)
  throw new Error('Expected a snapshot path and a positive sample count.');
if (!['miriclj', 'acl2', 'coalton', 'lem', 'maxima'].includes(application))
  throw new Error('Unknown snapshot application: ' + application);
const form = await readFile(new URL('./snapshot-checks/' + application + '.lisp', import.meta.url), 'utf8');
const bytes = await readFile(path);
const samples = [];
for (let run = 0; run < runs; run++) {
  global.gc?.();
  const cpu = process.cpuUsage();
  const start = performance.now();
  const vm = await loadMiricl(bytes);
  samples.push({ms: performance.now() - start, cpu: process.cpuUsage(cpu)});
  try {
    const result = await vm.evaluateAsync(form);
    assert.equal(result.output.trim(), 'T');
  } finally {
    vm.close();
  }
}
console.log(JSON.stringify({path, application, sha256: createHash('sha256').update(bytes).digest('hex'),
  bytes: bytes.length, node: process.version, explicitGC: Boolean(global.gc), samples}));
