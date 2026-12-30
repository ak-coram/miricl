// Measure warm calls through the public JS API, including the callback bridge.
// Source loading and compilation are reported separately.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {parseArgs} from 'node:util';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const {values: options} = parseArgs({options: {
  image: {type: 'string', default: 'build/miriel/site/miriel.wasm'},
  check: {type: 'boolean'}, json: {type: 'boolean'}, upstream: {type: 'string'}, emacs: {type: 'boolean'},
}});
const cases = {list: 2080, closure: 385, bind: 193, vector: 961};
const external = {fibn: 2178309, 'fibn-tc': 2178309, 'fibn-rec': 55,
  bubble: true, 'bubble-no-cons': true, inclist: true, 'listlen-tc': 8, 'map-closure': 4};

async function load(file) {
  return {source: await readFile(file, 'utf8'), file};
}
const sources = [await load(path.join(import.meta.dirname, 'core.el'))];
if (options.upstream) {
  // Use the original functions without the large random initializers and
  // editor-specific entry points. Keep file coordinates for diagnostics.
  const files = new Map();
  for (const name of Object.keys(external)) {
    const leaf = name.startsWith('fibn') ? 'fibn' : name;
    const file = path.resolve(options.upstream, 'benchmarks', leaf + '.el');
    if (!files.has(file)) files.set(file, await readFile(file, 'utf8'));
    const source = files.get(file);
    assert.match(source.split('\n')[0], /lexical-binding:\s*t\b/u, file);
    const key = '(defun elb-' + name + ' ';
    const index = source.indexOf('\n' + key) + 1;
    const next = source.indexOf('\n(', index);
    assert(index > 0 && next > index, 'Missing ' + key + 'in ' + file);
    const prefix = source.slice(0, index);
    sources.push({file, source: source.slice(index, next), lexical: true,
      line: prefix.split('\n').length, start: [...prefix].length});
  }
  sources.push(await load(path.join(import.meta.dirname, 'elpa.el')));
  Object.assign(cases, external);
}

function measure(fn, expected, label) {
  const check = () => assert.strictEqual(fn(), expected, label);
  check();
  if (options.check) return;
  for (let i = 0; i < 5; i++) check();
  function batch(count) {
    let result;
    const start = performance.now();
    for (let i = 0; i < count; i++) result = fn();
    const elapsed = performance.now() - start;
    assert.strictEqual(result, expected, label);
    return elapsed;
  }
  let calls = 1;
  while (batch(calls) < 20) calls *= 2;
  const samplesMs = Array.from({length: 5}, () => batch(calls));
  const medianUs = samplesMs.toSorted((a, b) => a - b)[2] * 1000 / calls;
  return {calls, samplesMs, medianUs};
}

const image = await readFile(options.image);
const report = {node: process.version, image: options.image, upstream: options.upstream, modes: {}};
const workloads = {empty: 42, ...cases};
if (options.emacs) {
  const dir = await mkdtemp(path.join(os.tmpdir(), 'miriel-reference-'));
  try {
    // core.el supplies the lexical-binding cookie for all these definitions.
    const file = path.join(dir, 'selected.el');
    await writeFile(file, sources.map(({source}) => source).join('\n'));
    const args = ['-Q', '--batch', '-l', path.join(import.meta.dirname, 'reference.el'),
      file, JSON.stringify(workloads)];
    if (options.check) args.push('check');
    report.modes.emacs = JSON.parse(execFileSync('emacs', args, {encoding: 'utf8'}));
  } finally {await rm(dir, {recursive: true, force: true});}
}
for (const mode of ['hir', 'native']) {
  const vm = await loadMiricl(image);
  try {
    const start = performance.now();
    for (const {source, ...origin} of sources)
      await vm.evaluateElisp(source, {...origin, mode});
    const preparationMs = performance.now() - start;
    const results = report.modes[mode] = {preparationMs, cases: {}};
    for (const [name, expected] of Object.entries(workloads)) {
      const label = mode + ' ' + name;
      const timing = measure(vm.elispFunction('miriel-bench-' + name), expected, label);
      results.cases[name] = {expected, ...timing};
    }
  } catch (error) {
    throw new Error(mode + ': ' + (error.diagnostic?.text ?? error.message));
  } finally {vm.close();}
}
if (options.json) console.log(JSON.stringify(report, null, 2));
else {
  for (const [mode, results] of Object.entries(report.modes))
    console.log(mode, results.version ?? report.node, 'verified', Object.keys(cases).length,
      'workloads, preparation', results.preparationMs.toFixed(1), 'ms');
  if (!options.check) {
    console.log('Warm median µs/call, including call overhead');
    const row = (key, values) => console.log(key.padEnd(18), ...values.map(x => x.padStart(12)));
    row('workload', Object.keys(report.modes));
    for (const name of Object.keys(workloads))
      row(name, Object.values(report.modes).map(r => r.cases[name].medianUs.toFixed(2)));
  }
}
