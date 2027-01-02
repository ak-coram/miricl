// Run the entire GNU ERT inventory, including tests registered by macros.
import assert from 'node:assert/strict';
import {execFileSync, fork} from 'node:child_process';
import {appendFileSync, mkdirSync, mkdtempSync, rmSync, statSync, writeFileSync} from 'node:fs';
import {availableParallelism, tmpdir} from 'node:os';
import {join, resolve} from 'node:path';
import {diagnostic, prepare} from './ert-file.mjs';

export function inventory() {
  // Follow ELFILES in GNU test/Makefile.in, including optional suites.
  // Keep the entire test tree available as data, including manual/etags.
  const files = execFileSync('git', ['-C', 'miriel/upstream', 'ls-files', '-z', '--', 'test/'],
    {encoding: 'utf8'}).split('\0').filter(Boolean);
  const suites = files.filter(file => {
    const parts = file.split('/');
    const name = parts.pop();
    return name.endsWith('.el') && !name.startsWith('.') &&
      !parts.some(dir => ['manual', 'data', 'infra'].includes(dir) || dir.endsWith('resources'));
  }).sort();
  assert(suites.length, 'Missing pinned GNU Emacs test checkout');
  // Tests that inspect the source tree need the original paths as well
  // as the installed editor's private library and data directories.
  files.push('admin/cus-test.el', 'admin/unidata/NormalizationTest.txt', 'lib-src/seccomp-filter.c',
    'lisp/simple.el', 'lisp/subr.el', 'lisp/dired.el', 'lisp/play/tetris.el', 'lisp/emacs-lisp/comp.el',
    'nextstep/GNUstep/Emacs.base/Resources/emacs.tiff',
    'src/cygw32.c', 'src/alloc.c', 'src/atimer.c', 'src/w32xfns.c', 'src/xdisp.c',
    'src/buffer.c', 'src/cmds.c', 'src/editfns.c');
  return {files, suites};
}

export function runSuite(site, image, mode, file, report) {
  // One process per file, like GNU make check. A trap, crash or timeout
  // leaves the last test name and the remaining registry in the report.
  return new Promise(resolve => {
    let completed = false, failed = false, current, pending = new Set();
    const record = event => {
      if (event.event === 'complete') completed = true;
      if (event.event === 'failure') failed = true;
      if (event.event === 'list') pending = new Set(event.names);
      if (event.event === 'test') current = event.name;
      if (event.event === 'result') {
        pending.delete(event.name);
        current = undefined;
      }
      report({mode, ...event});
    };
    record({event: 'start', file});
    const worker = fork(new URL('ert-file.mjs', import.meta.url), [site, image, mode, file], {
      timeout: fileTimeout(file, 'browser'), killSignal: 'SIGKILL',
    });
    worker.on('message', record);
    worker.on('error', error => record({event: 'failure', file, phase: 'worker', details: diagnostic(error)}));
    worker.on('close', (code, signal) => {
      if ((!completed || code || signal || pending.size) && (!failed || signal || pending.size))
        record({event: 'failure', file, phase: 'worker', name: current, unfinished: [...pending],
          details: worker.killed ? 'EMACS_TEST_TIMEOUT exceeded' : 'Incomplete suite, exit ' + (signal ?? code)});
      resolve();
    });
  });
}

// Scanning Unicode and loading every Custom dependency can each exceed
// GNU's per-file timeout on hosted runners.
const jobTimeout = new Set([
  'test/misc/test-custom-deps.el',
  'test/lisp/international/ucs-normalize-tests.el',
]);

export function fileTimeout(file, target) {
  // Only Node runs Tramp's mock shell for every quoted and unquoted
  // filename in the language samples. Let the Actions job bound this run.
  const mockShell = target === 'node' && file === 'test/lisp/net/tramp-tests.el';
  if (process.env.GITHUB_ACTIONS === 'true' && (jobTimeout.has(file) || mockShell)) return 0;
  return Number(process.env.EMACS_TEST_TIMEOUT ?? 0) * 1000;
}

// These exercise large data sets, whole libraries or long-running processes.
// Spread them across runners and start them while other workers can still
// drain the queue. Source size alone misses e.g. test-custom-deps.el.
const slow = new Set([
  ...jobTimeout,
  'test/lisp/eshell/esh-proc-tests.el',
  'test/lisp/progmodes/js-tests.el',
  'test/lisp/simple-tests.el',
  'test/lisp/calendar/icalendar-recur-tests.el',
  'test/lisp/help-fns-tests.el',
  'test/lisp/electric-tests.el',
]);

export function shardFiles(suites, index, total) {
  assert(Number.isSafeInteger(index) && index >= 0 && Number.isSafeInteger(total) && index < total);
  if (total === 1) return suites;
  const sizes = new Map(suites.map(file => [file, statSync(join('miriel/upstream', file)).size]));
  return suites.toSorted((a, b) => Number(slow.has(b)) - Number(slow.has(a)) || sizes.get(b) - sizes.get(a))
    .filter((file, i) => i % total === index);
}

export async function runShard(files, run) {
  // Keep the local suite serial. Each CI worker owns one child at a time.
  const count = process.env.GITHUB_ACTIONS ? Math.min(files.length, availableParallelism()) : 1;
  console.log('Running', files.length, 'GNU ERT files with', count, 'workers');
  const queue = files.values();
  const errors = [];
  await Promise.all(Array.from({length: count}, async () => {
    for (const file of queue) {
      try {await run(file);}
      catch (error) {errors.push(new Error(file, {cause: error}));}
    }
  }));
  // Finish the inventory before surfacing setup or cleanup failures.
  if (errors.length) throw new AggregateError(errors, 'GNU ERT worker failures');
}

async function main(site, index, total) {
  const {files, suites} = inventory();
  const mode = 'native';
  const shard = shardFiles(suites, index, total);
  assert(shard.length, 'Empty ERT shard');
  const jobs = shard.map(file => ({mode, file}));
  mkdirSync('build', {recursive: true});
  const path = 'build/mirimacs-ert-' + index + '.jsonl';
  writeFileSync(path, JSON.stringify({event: 'inventory', jobs}) + '\n');
  const directory = mkdtempSync(join(tmpdir(), 'mirimacs-ert-'));
  let failures = 0, tests = 0;
  const outcomes = {};
  function record(event) {
    appendFileSync(path, JSON.stringify(event) + '\n');
    const {mode, file, status, name, details} = event;
    if (event.event === 'start') console.log(mode, file);
    if (event.event === 'result') {
      tests++;
      outcomes[status] = (outcomes[status] ?? 0) + 1;
    }
    if (event.event === 'failure' || status === 'unexpected' || status === 'error') {
      failures++;
      console.error(mode, file, name ?? event.phase, details);
    }
  }
  try {
    const image = join(directory, mode + '.wasm');
    try {
      writeFileSync(image, await prepare(site, mode, files));
    } catch (error) {
      record({event: 'failure', phase: 'prepare', mode, details: diagnostic(error)});
    }
    if (!failures) await runShard(shard, file => runSuite(site, image, mode, file, record));
  } finally {rmSync(directory, {force: true, recursive: true});}
  record({event: 'summary', tests, outcomes, failures});
  console.log(tests, 'ERT results', outcomes, failures, 'failures. Report:', path);
  if (failures || !tests) process.exitCode = 1;
}

if (import.meta.main) {
  const [site = 'build/mirimacs', index = '0', total = '1'] = process.argv.slice(2);
  await main(resolve(site), Number(index), Number(total));
}
