// node benchmarks/summarize-miriclj.mjs build/miriclj-bench-...
import {readFileSync} from 'node:fs';
import path from 'node:path';

const [dir, ...extra] = process.argv.slice(2);
if (!dir || extra.length) throw Error('Expected one benchmark output directory');
const run = JSON.parse(readFileSync(path.join(dir, 'run.json'), 'utf8'));
const records = readFileSync(path.join(dir, 'samples.jsonl'), 'utf8').trim().split('\n')
  .filter(Boolean).map(line => JSON.parse(line));
const median = sorted => (sorted[Math.floor((sorted.length - 1) / 2)] + sorted[Math.floor(sorted.length / 2)]) / 2;
const format = ms => Number(ms.toPrecision(4)).toString();
function stats(name, runtime, phase) {
  const values = records.filter(r => r.phase === phase && r.name === name && r.runtime === runtime)
    .map(r => r.ticks / r.iterations / 1e6).sort((a, b) => a - b);
  if (!values.length) return {text: '—'};
  const mid = median(values);
  return {mid, text: format(mid) + ' [' + format(values[0]) + '–' + format(values.at(-1)) + '] (' + values.length + ')'};
}
function row(name, phase) {
  const wasm = stats(name, 'miriclj', phase), jvm = stats(name, 'jvm', phase);
  const ratio = wasm.mid === undefined || !jvm.mid ? '—' : format(wasm.mid / jvm.mid) + '×';
  return [wasm.text, jvm.text, ratio];
}
console.log('Milliseconds per invocation. Each cell gives the median [minimum–maximum] (number of observations).');
console.log('Cold observations run through the first verified result. Warm observations are checked batches normalized by iterations.\n');
console.log('| Case | Input | Expected check | Cold miriclj | Cold JVM | Ratio | Warm miriclj | Warm JVM | Ratio |');
console.log('|---|---|---:|---:|---:|---:|---:|---:|---:|');
for (const {name, input, expected} of run.cases) {
  console.log('| ' + [name, input, expected, ...row(name, 'cold'), ...row(name, 'warm')].join(' | ') + ' |');
}
const failures = records.filter(r => r.phase === 'error');
if (failures.length) {
  console.log('\nFailed launches\n');
  for (const r of failures) console.log('-', r.name, r.runtime, r.launch, r.message);
}
