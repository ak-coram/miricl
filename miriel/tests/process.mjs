// node miriel/tests/process.mjs [build/miriel/site/miriel.wasm]
import assert from 'node:assert/strict';
import {copyFile, mkdir, mkdtemp, readFile, rm, symlink} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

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
  await testProcessMount(moduleDirectory => loadMiricl(image, {moduleDirectory}));
  await testUnavailable(await loadMiricl(image, {processDirectory: false}));
  console.log('miriel synchronous programs, output, errors and disabled host passed.');
}
