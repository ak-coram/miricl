// Profile a warmed benchmark on the packaged image, separate from throughput runs.
// node --experimental-wasm-wasmfx benchmarks/profile-miriclj.mjs SITE CASE CALLS PREFIX
import fs from 'node:fs/promises';
import {createHash} from 'node:crypto';
import path from 'node:path';
import {openNodeSession} from '../miriclj/node.mjs';
import {startWasmProfile} from '../scripts/wasm-profile.mjs';
import {cases} from './miriclj-cases.mjs';

const [site, name, count, prefix, ...extra] = process.argv.slice(2);
const workload = cases.find(c => c.name === name), calls = Number(count);
if (!site || !workload || !Number.isSafeInteger(calls) || calls < 1 || !prefix || extra.length)
  throw Error('Expected SITE CASE POSITIVE-CALL-COUNT OUTPUT-PREFIX');
const image = await fs.readFile(path.join(site, 'miriclj-image.wasm.gz'));
const session = await openNodeSession({site});
const marks = [];
globalThis.miricljBenchmarkMark = () => { marks.push(Number(process.hrtime.bigint() / 1000n)); };
async function evaluate(source, file) {
  const result = await session.evaluate(source, {mode: 'native', file});
  if (result.aborted) throw Error(result.output || 'Evaluation aborted');
  return result.value;
}
try {
  await evaluate(workload.source, name + '.clj');
  for (const file of ['miriclj-clock.clj', 'miriclj-batch.clj', 'miriclj-profile.clj'])
    await evaluate(await fs.readFile(new URL(file, import.meta.url), 'utf8'), file);
  async function run(n) {
    marks.length = 0;
    const value = await evaluate(`(bench-profile ${n})`, 'profile-call.clj');
    if (value !== String(workload.expected) || marks.length !== 2)
      throw Error('Unexpected profile result or window: ' + value);
  }
  await run(1);
  const stop = await startWasmProfile(session.vm, image, prefix);
  try {
    await run(calls);
    // Keep guest boundaries even if symbol resolution fails after sampling.
    await fs.mkdir(path.dirname(prefix), {recursive: true});
    await fs.writeFile(prefix + '.window.json', JSON.stringify({name, calls, checked: workload.expected,
      boundsMicroseconds: marks}) + '\n');
  }
  finally { await stop(); }
} finally {
  delete globalThis.miricljBenchmarkMark;
  session.close();
}

const profile = JSON.parse(await fs.readFile(prefix + '.cpuprofile', 'utf8'));
const [start, end] = marks;
if (!(profile.startTime <= start && start < end && end <= profile.endTime))
  throw Error('The guest marker and V8 profile clocks require a common monotonic time base.');
const nodes = new Map(profile.nodes.map(node => [node.id, node]));
const parents = new Map();
for (const node of profile.nodes) for (const child of node.children ?? []) parents.set(child, node.id);
const self = new Map(), inclusive = new Map();
const add = (table, key, duration) => table.set(key, (table.get(key) ?? 0) + duration);
let time = profile.startTime, observed = 0, samples = 0;
for (let i = 0; i < profile.samples.length; i++) {
  const next = time + profile.timeDeltas[i];
  const duration = Math.min(end, next) - Math.max(start, time);
  time = next;
  if (duration <= 0) continue;
  let id = profile.samples[i];
  const key = node => node.callFrame.functionName || '(anonymous)';
  add(self, key(nodes.get(id)), duration);
  const stack = new Set();
  while (id !== undefined) {
    stack.add(key(nodes.get(id)));
    id = parents.get(id);
  }
  for (const frame of stack) add(inclusive, frame, duration);
  observed += duration;
  samples++;
}
if (!samples || observed < 0.98 * (end - start))
  throw Error('Guest profile coverage was insufficient');
const ranked = table => [...table].sort((a,b) => b[1] - a[1])
  .map(([frame, microseconds]) => ({frame, microseconds, percent: 100 * microseconds / observed}));
const summary = {name, calls, checked: workload.expected, node: process.version, v8: process.versions.v8,
  compressedImageSha256: createHash('sha256').update(image).digest('hex'),
  fixtureSha256: createHash('sha256').update(workload.source).digest('hex'),
  boundsMicroseconds: marks, observedMicroseconds: observed, samples,
  self: ranked(self), inclusive: ranked(inclusive)};
await fs.writeFile(prefix + '.guest.json', JSON.stringify(summary, null, 2) + '\n');
console.log(name, samples, 'guest samples;', prefix + '.guest.json');
