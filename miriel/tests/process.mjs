// node miriel/tests/process.mjs [build/miriel/site/miriel.wasm]
import assert from 'node:assert/strict';
import {copyFile, mkdir, mkdtemp, readFile, rm, symlink} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {startProcess} from '../process.mjs';

export async function testProcessStreams() {
  const requests = new Set();
  let gate = Promise.withResolvers();
  function wake() {
    gate.resolve();
    gate = Promise.withResolvers();
  }
  let child = startProcess(import.meta.dirname, requests, fn => fn(), '/', process.execPath,
    ['process.child.mjs', 'stream'], null, null, null, wake, true);
  assert(child.pid, child.programError ?? child.directoryError);
  async function next(stderr = false) {
    let event;
    while (!(event = child.take(!stderr, stderr))) {
      assert(requests.has(child), 'Process closed before delivering all events');
      await gate.promise;
    }
    return event;
  }
  async function drain() {
    let output = '', errors = '';
    for (;;) {
      const event = await next();
      if (event.output === undefined) {
        assert.deepEqual(event, {status: 0, signal: null});
        return {output, errors};
      }
      if (event.fromError) errors += event.output;
      else output += event.output;
    }
  }
  try {
    // The child waits for input before completing a split UTF-8 character.
    const split = Buffer.from('out\n😀');
    const prefix = split.subarray(0, -2).toString('latin1');
    let output = '';
    while (output.length < prefix.length) output += (await next()).output;
    assert.equal(output, prefix);
    const text = Buffer.from('λ😀'.repeat(250000)).toString('latin1') + '\x00\x80\xff';
    assert.notEqual(child.write(text), null);
    while (child.writable() === false) await gate.promise;
    assert.equal(child.end(), true);
    assert.equal(child.end(), true);
    assert.equal(child.write('closed'), null);
    output += (await drain()).output;
    assert(output === split.toString('latin1') + text);
    // A targeted wait for the main child can leave stderr unread.
    // The host has reaped the child but its handle is still attached.
    assert.equal(child.kill('SIGINT'), null);
    assert.equal(child.kill('SIGUNKNOWN'), false);
    let errors = '';
    for (;;) {
      const event = await next(true);
      if (event.eof) break;
      errors += event.output;
    }
    assert.equal(errors, 'err\n');
    assert.equal(requests.size, 0);
    assert.equal(child.end(), false);
  } finally {child.dispose();}

  if (process.platform === 'win32') return;
  for (const connect of [true, false]) {
    // Two stdout writes with a diagnostic between them. The diagnostic
    // must not move past the second write when reads are coalesced.
    const literal = 'λ😀 ; * "$HOME" $(echo hello)';
    const request = startProcess(import.meta.dirname, requests, fn => fn(), '/', process.execPath,
      ['process.child.mjs', '0', literal], null, null, null, wake, false);
    try {
      if (connect) await request.connect();
      child = request.launch();
    } finally {request.dispose();}
    assert(child.pid, child.programError ?? child.directoryError);
    try {
      const {output, errors} = await drain();
      // Sync callbacks and hosts without local IPC retain independent
      // descriptors. Check each stream's complete bytes in that case.
      if (!connect || errors) {
        assert.equal(errors, 'err\n');
        assert.equal(output, Buffer.from('out\n' + literal).toString('latin1'));
      } else {
        assert.equal(output, Buffer.from('out\nerr\n' + literal).toString('latin1'));
      }
      assert.equal(requests.size, 0);
    } finally {child.dispose();}
  }
}

export async function testProcessMount(open, ...extra) {
  const base = await mkdtemp(path.join(tmpdir(), 'miriel-test-'));
  const directory = path.join(base, 'root');
  try {
    await mkdir(path.join(directory, 'work'), {recursive: true});
    await mkdir(path.join(base, 'other'));
    await symlink(path.join(base, 'other'), path.join(directory, 'escape'), 'junction');
    await copyFile(new URL('process.child.mjs', import.meta.url), path.join(directory, 'work', 'child.mjs'));
    // gnulib looks at the host settings, independent of setenv in Lisp.
    const omp = ['OMP_NUM_THREADS', 'OMP_THREAD_LIMIT'];
    const original = omp.map(name => process.env[name]);
    let vm;
    try {
      process.env.OMP_NUM_THREADS = ' 4,2';
      process.env.OMP_THREAD_LIMIT = '3';
      vm = await open(directory);
    } finally {
      omp.forEach((name, i) => {
        if (original[i] === undefined) delete process.env[name];
        else process.env[name] = original[i];
      });
    }
    try {
      assert.equal((await vm.evaluateElisp('(emacs-pid)')).value, String(process.pid));
      assert.equal((await vm.evaluateElisp('(num-processors)')).value, '3');
      const cases = [[new URL('process.el', import.meta.url), 'process-ok'], ...extra];
      for (const [url, expected] of cases) {
        const source = await readFile(url, 'utf8'), file = url.pathname;
        for (const mode of ['hir', 'native']) {
          for (const lexical of [false, true]) {
            const {value} = await vm.evaluateElisp(source, {mode, lexical, file});
            assert.equal(value, expected, file + ' ' + mode + ' lexical=' + lexical);
          }
        }
      }
      assert.deepEqual(await readFile(path.join(directory, 'work', 'binary')),
        Buffer.from('out\nerr\n\xff', 'latin1'));
    } finally {vm.close();}
  } finally {await rm(base, {recursive: true, force: true});}
}

export async function testUnavailable(vm) {
  try {
    const file = 'process.unavailable.el';
    const {value} = await vm.evaluateElisp(await readFile(new URL(file, import.meta.url), 'utf8'), {file});
    assert.match(value, /Subprocesses|Process execution/u);
  } finally {vm.close();}
}

if (import.meta.main) {
  const image = process.argv[2] ?? 'build/miriel/site/miriel.wasm';
  await testProcessStreams();
  await testProcessMount(moduleDirectory => loadMiricl(image, {moduleDirectory}));
  await testUnavailable(await loadMiricl(image, {processDirectory: false}));
  console.log('miriel subprocesses, output, errors and disabled host passed.');
}
