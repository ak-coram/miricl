// Run from the checkout root. The optional target and round count are positive integers.
import {spawnSync, execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {readFileSync} from 'node:fs';
import {join} from 'node:path';
import {openNodeSession} from '../miriclj/node.mjs';

const [runtime, target = '50', rounds = '7', ...extra] = process.argv.slice(2);
if (!runtime || extra.length || ![target, rounds].every(x => /^[1-9]\d*$/u.test(x) && Number.isSafeInteger(+x)))
  throw Error('Expected sbcl|SITE [target-ms [rounds]]');
const root = 'miriclj/benchmarks/let-go/benchmark/';
const driver = 'benchmarks/miriclj-compiler.lisp';
const cases = ['loop-recur', 'reduce', 'persistent-map'];
const inputs = cases.map(name => root + name + '.clj');
const sha = data => createHash('sha256').update(data).digest('hex');
const git = (...args) => execFileSync('git', args);
const host = runtime === 'sbcl';
const setup = 'benchmarks/miriclj-compiler-' + (host ? 'sbcl' : 'guest') + '.lisp';
const expression = '(miriclj::run-miriclj-compiler "' + (host ? root : '/') + '" ' + target + ' ' + rounds + ')';
console.log(JSON.stringify({runtime, targetMs: +target, rounds: +rounds, revision: git('rev-parse', 'HEAD').toString().trim(),
  compilerAndFrontendDiffSha256: sha(git('diff', '--no-ext-diff', 'HEAD', '--', ':(top,glob)*.lisp',
    ':(top,glob)*.asd', ':(top,glob)miriclj/*.lisp')),
  letGoRevision: git('-C', root, 'rev-parse', 'HEAD').toString().trim(), node: process.version, flags: process.execArgv,
  files: Object.fromEntries([...inputs, driver, setup, 'benchmarks/miriclj-compiler.mjs']
    .map(file => [file, sha(readFileSync(file))]))}));

let output;
if (host) {
  const cmd = process.env.SBCL || 'sbcl';
  console.log(execFileSync(cmd, ['--version'], {encoding: 'utf8'}).trim());
  const result = spawnSync(cmd, ['--noinform', '--disable-debugger', '--no-userinit', '--no-sysinit',
    '--load', setup, '--load', driver, '--eval', expression, '--quit'], {encoding: 'utf8', maxBuffer: 16 << 20});
  if (result.status !== 0) throw result.error || Error(result.stdout + result.stderr);
  output = result.stdout;
} else {
  console.log(JSON.stringify({imageSha256: sha(readFileSync(join(runtime, 'miriclj-image.wasm.gz'))),
    buildMode: process.env.MIRICL_BUILD_MODE || 'unspecified'}));
  const session = await openNodeSession({site: runtime});
  try {
    for (const file of [driver, setup, ...inputs])
      session.vm.mountFile('/' + file.split('/').pop(), readFileSync(file));
    const evaluate = async code => {
      const result = await session.vm.evaluateAsync(code, {eof: true});
      if (result.error || result.incomplete) throw Error(result.output);
      return result.output;
    };
    console.log((await evaluate('(load "/miriclj-compiler-guest.lisp")')).trim());
    output = await evaluate(expression);
  } finally {session.close();}
}

const artifacts = new Set(), samples = new Set();
let clock;
for (const line of output.split(/\r?\n/u)) {
  const item = /^(HIR|LITERALS|WASM) (\S+) (.+)$/u.exec(line);
  if (item) {
    const [, kind, name, value] = item;
    let data = value;
    if (kind === 'WASM') {
      if (!/^\(\d+( \d+)*\)$/u.test(value)) throw Error('Invalid byte list for ' + name);
      data = Uint8Array.from(value.slice(1, -1).split(' ').map(Number));
      new WebAssembly.Module(data);
    }
    console.log('ARTIFACT', name, kind, sha(data));
    artifacts.add(name + ' ' + kind);
  }
  if (/^CLOCK [1-9]\d*$/u.test(line)) {clock = Number(line.slice(6)); console.log(line);}
  const sample = /^SAMPLE (\S+) (READ|LOWER|EMIT) (\d+) ([1-9]\d*) (\d+)$/u.exec(line);
  if (sample) {
    samples.add(sample.slice(1, 4).join(' '));
    console.log(line);
  }
}
for (const name of cases) {
  for (const kind of ['HIR', 'LITERALS', 'WASM'])
    if (!artifacts.has(name + ' ' + kind)) throw Error('Missing ' + kind + ' for ' + name);
  for (const phase of ['READ', 'LOWER', 'EMIT'])
    for (let i = 0; i < Number(rounds); i++)
      if (!samples.has([name, phase, i].join(' '))) throw Error('Missing sample for ' + name + ' ' + phase);
}
if (!clock) throw Error('Missing clock frequency');
