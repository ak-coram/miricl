// Run from any directory. Set CLJ_CLASSPATH for java -cp ... clojure.main,
// or use the installed Clojure CLI. See --help for individual controls.
import {spawn, execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readFileSync, writeFileSync, appendFileSync, mkdirSync, openSync, closeSync} from 'node:fs';
import {hostname, cpus} from 'node:os';
import path from 'node:path';
import {createInterface} from 'node:readline';
import {fileURLToPath} from 'node:url';
import {parseArgs} from 'node:util';
import {gunzipSync} from 'node:zlib';
import {cases} from './miriclj-cases.mjs';

const options = Object.fromEntries([
  'out', 'site', 'cases', 'launches', 'samples', 'target-ms', 'runtimes', 'inspect', 'build-mode',
].map(key => [key, {type: 'string'}]));
options.help = options.list = {type: 'boolean'};
const {values} = parseArgs({options});
if (values.help || values.list) {
  console.log(values.list ? cases.map(c => c.name).join('\n') :
    'node --experimental-wasm-wasmfx benchmarks/run-miriclj.mjs [--out DIR] [--site DIR] [--cases NAME,...]\n' +
    '  [--launches 2] [--samples 3] [--target-ms 100] [--runtimes miriclj,jvm] [--build-mode TEXT]\n' +
    '  [--inspect bench-run,reduce,cl:miriclj::range-sequence] [--list]\n' +
    'CLJ_CLASSPATH selects java -cp ... clojure.main. Otherwise the runner uses clojure -M.\n' +
    '--inspect runs a separate, untimed miriclj process for each selected case.');
  process.exit(0);
}
const root = fileURLToPath(new URL('../', import.meta.url));
const bench = name => path.join(root, 'benchmarks', name);
const site = path.resolve(values.site || path.join(root, 'build/miriclj/site'));
const out = path.resolve(values.out || path.join(root, 'build/miriclj-bench-' + Date.now()));
const selected = values.cases ? values.cases.split(',').map(name => {
  const match = cases.find(c => c.name === name);
  if (!match) throw Error('Unknown case: ' + name);
  return match;
}) : cases;
const runtimes = (values.runtimes || 'miriclj,jvm').split(',');
if (runtimes.some(r => !['miriclj', 'jvm'].includes(r)) || new Set(runtimes).size !== runtimes.length)
  throw Error('Expected distinct runtimes chosen from miriclj,jvm');
function positive(key, fallback) {
  const value = Number(values[key] ?? fallback);
  if (!Number.isSafeInteger(value) || value <= 0) throw Error('Expected positive integer --' + key);
  return value;
}
const launches = positive('launches', 2);
const samples = positive('samples', 3);
const targetNs = positive('target-ms', 100) * 1e6;
const hash = data => createHash('sha256').update(data).digest('hex');
const revision = dir => execFileSync('git', ['-C', dir, 'rev-parse', 'HEAD'], {encoding: 'utf8'}).trim();
const gitlinks = ['let-go', 'clojure-benchmarks', 'clojurescript', 'test.benchmark'];
mkdirSync(out, {recursive: true});
const log = path.join(out, 'samples.jsonl');
writeFileSync(log, '', {flag: 'wx'});
const record = data => appendFileSync(log, JSON.stringify(data) + '\n');

const prepared = selected.map(({name, source, input, provenance, expected}) => {
  const fixture = path.join(out, name + '.clj');
  writeFileSync(fixture, source);
  return {name, fixture, sha256: hash(source), expected, input, provenance};
});
const image = readFileSync(path.join(site, 'miriclj-image.wasm.gz'));
const metadata = {
  revision: revision(root), submodules: Object.fromEntries(gitlinks.map(name =>
    [name, revision(path.join(root, 'miriclj/benchmarks', name))])),
  node: process.version, v8: process.versions.v8, host: hostname(), cpu: cpus()[0]?.model,
  buildMode: values['build-mode'] || 'unspecified', site, imageSha256: hash(gunzipSync(image)),
  compressedImageSha256: hash(image), nodeFlags: process.execArgv,
  classpath: process.env.CLJ_CLASSPATH, javaOptions: process.env._JAVA_OPTIONS,
  javaToolOptions: process.env.JAVA_TOOL_OPTIONS, jdkJavaOptions: process.env.JDK_JAVA_OPTIONS,
  cli: process.argv.slice(2), launches, samples, targetNs, runtimes, cases: prepared,
  drivers: Object.fromEntries(['run-miriclj.mjs', 'miriclj-worker.mjs', 'miriclj-batch.clj',
    'miriclj-jvm.clj', 'miriclj-clock.clj', 'miriclj-cases.clj', 'miriclj-cases.mjs']
    .map(name => [name, hash(readFileSync(bench(name)))])),
};
writeFileSync(path.join(out, 'run.json'), JSON.stringify(metadata, null, 2) + '\n');

function commandFor(runtime, fixture) {
  if (runtime === 'miriclj')
    return [process.execPath, ...process.execArgv, bench('miriclj-worker.mjs'), site, fixture];
  const clj = process.env.CLJ_CLASSPATH ?
    [process.env.JAVA || 'java', '-cp', process.env.CLJ_CLASSPATH, 'clojure.main'] :
    [process.env.CLOJURE || 'clojure', '-M'];
  return [...clj, bench('miriclj-jvm.clj'), fixture, bench('miriclj-batch.clj')];
}

async function trial(runtime, workload, launch) {
  const {name, fixture, expected} = workload;
  const command = commandFor(runtime, fixture);
  const stderr = path.join(out, [name, runtime, launch, 'stderr'].join('.'));
  const fd = openSync(stderr, 'w');
  const start = process.hrtime.bigint();
  const child = spawn(command[0], command.slice(1), {cwd: root, stdio: ['pipe', 'pipe', fd]});
  closeSync(fd);
  const exit = new Promise(resolve => {
    child.once('error', error => resolve({error: error.message}));
    child.once('close', (status, signal) => resolve({status, signal}));
  });
  // A child may fail while the controller is writing the next request.
  child.stdin.on('error', () => {});
  const lines = createInterface({input: child.stdout})[Symbol.asyncIterator]();
  const base = {name, runtime, launch, pid: child.pid};
  const save = row => record({...base, ...row});
  save({phase: 'launch', command, stderr});
  async function next() {
    const {value, done} = await lines.next();
    if (done) throw Error('Unexpected end of output: ' + JSON.stringify(await exit) + ', see ' + stderr);
    return value;
  }
  async function batch(phase, iterations, index) {
    child.stdin.write(iterations + '\n');
    const line = await next();
    const m = /^BATCH \[(\d+)\s+(-?\d+)\]$/u.exec(line);
    if (!m || Number(m[2]) !== expected) throw Error('Unexpected batch result: ' + line);
    const ticks = Number(m[1]);
    if (!Number.isSafeInteger(ticks)) throw Error('Invalid timer: ' + line);
    save({phase, index, iterations, ticks, unit: 'ns', result: Number(m[2])});
    return ticks;
  }
  try {
    const line = await next();
    const m = /^COLD (-?\d+)$/u.exec(line);
    if (!m || Number(m[1]) !== expected) throw Error('Unexpected cold result: ' + line);
    save({phase: 'cold', iterations: 1, ticks: Number(process.hrtime.bigint() - start),
      unit: 'ns', result: expected});
    const ready = await next();
    const timing = /^READY (\d+) (\S+) (\S+)$/u.exec(ready);
    if (!timing || Number(timing[1]) <= 0) throw Error('Unexpected clock/version: ' + ready);
    const resolutionNs = Number(timing[1]);
    save({phase: 'ready', resolutionNs, version: timing[2], engine: timing[3]});
    const goal = Math.max(targetNs, 100 * resolutionNs);
    let iterations = 1;
    let warmBatches = 0;
    for (let i = 0; warmBatches < 2; i++) {
      const elapsed = await batch('warmup', iterations, i);
      if (elapsed >= goal) warmBatches++;
      else {
        warmBatches = 0;
        iterations *= Math.min(16, Math.max(2, Math.ceil(goal / Math.max(1, elapsed))));
        if (!Number.isSafeInteger(iterations)) throw Error('Clock failed to advance during calibration');
      }
    }
    for (let index = 0; index < samples; index++) await batch('warm', iterations, index);
    child.stdin.end();
    const result = await exit;
    if (result.status !== 0) throw Error('Child failure: ' + JSON.stringify(result));
    save({phase: 'done'});
  } catch (error) {
    save({phase: 'error', message: error.message});
    child.stdin.end();
    if (child.exitCode === null && child.signalCode === null) child.kill();
    await exit;
    throw error;
  }
}
if (values.inspect) {
  if (!/^[\w.*+!?<>/:=-]+(?:,[\w.*+!?<>/:=-]+)*$/u.test(values.inspect))
    throw Error('Expected comma-separated Var names or cl:package::function names');
  for (const {name, fixture} of prepared) {
    const output = openSync(path.join(out, name + '.disassembly'), 'w');
    try {
      const [cmd, ...args] = commandFor('miriclj', fixture);
      execFileSync(cmd, [...args, values.inspect], {cwd: root, stdio: ['ignore', output, output]});
    } finally { closeSync(output); }
  }
} else {
  for (let launch = 1; launch <= launches; launch++) {
    const order = launch % 2 ? runtimes : [...runtimes].reverse();
    for (const workload of prepared) {
      for (const runtime of order) {
        console.error(workload.name, runtime, launch);
        try { await trial(runtime, workload, launch); }
        catch (error) { console.error(error.message); process.exitCode = 1; }
      }
    }
  }
}
console.log(out);
