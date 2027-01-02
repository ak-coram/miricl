// Use only on disposable runners. The terminal launcher has the same
// access to local files and subprocesses as the user who starts it.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {closeSync, copyFileSync, mkdirSync, mkdtempSync, openSync, symlinkSync} from 'node:fs';
import {rm} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {dirname, join, resolve} from 'node:path';
import {fileTimeout, inventory, runShard, shardFiles} from './ert-suite.mjs';
import {pinnedLispFiles} from './history.mjs';

const [site, index, total] = process.argv.slice(2);
const {files, suites} = inventory();
const shard = shardFiles(suites, Number(index), Number(total));
assert(shard.length, 'Empty Node ERT shard');
const entry = resolve(site, 'node.mjs');
const setup = join(import.meta.dirname, 'ert-suite.el');
const reports = resolve('build', 'mirimacs-node-ert-' + index);

function fixtures(file) {
  // cus-test-get-lisp-files runs find and grep in the source tree.
  // Only these suites need a complete, host-visible copy of lisp/.
  if (!/^test\/misc\/test-custom-(?:opts|noloads|libs)\.el$/u.test(file)) return files;
  return new Set([...files, ...pinnedLispFiles()]);
}

let failures = 0;
await runShard(shard, async file => {
  const directory = mkdtempSync(join(tmpdir(), 'mirimacs-node-ert-'));
  const log = join(reports, file + '.log');
  console.log(file);
  try {
    // Match npm's POSIX launcher. GNU tests can strip the executable
    // suffix before reinvoking the editor, turning node.mjs into node.
    let launcher = entry;
    if (process.platform !== 'win32') {
      launcher = join(directory, 'bin', 'mirimacs');
      mkdirSync(dirname(launcher));
      symlinkSync(entry, launcher);
    }
    // Some tests write next to the file being loaded. Give each invocation
    // a fresh copy of its fixtures.
    for (const name of fixtures(file)) {
      const target = join(directory, name);
      mkdirSync(dirname(target), {recursive: true});
      copyFileSync(join('miriel/upstream', name), target);
    }
    mkdirSync(dirname(log), {recursive: true});
    const fd = openSync(log, 'w');
    try {
      const child = spawn(process.execPath, [launcher, '-Q', '--batch',
        '-l', setup, '-f', 'mirimacs-ert-batch-load', join(directory, file),
        '-f', 'ert-run-tests-batch-and-exit'], {
        cwd: join(directory, 'test'),
        env: {PATH: process.env.PATH, HOME: '/nonexistent', TMPDIR: directory, LANG: 'C'},
        stdio: ['ignore', fd, fd],
        timeout: fileTimeout(file, 'node'), killSignal: 'SIGKILL',
      });
      const [code, signal] = await once(child, 'close');
      if (code !== 0) {
        failures++;
        console.error(file, child.killed ? 'EMACS_TEST_TIMEOUT exceeded' : signal ?? 'exit ' + code);
      }
    } catch (error) {
      failures++;
      console.error(file, error.message);
    } finally {closeSync(fd);}
  } finally {
    // Ispell leaves an empty mode-000 directory. Async rm can remove
    // it directly, while rmSync tries to read it and fails with EACCES.
    await rm(directory, {force: true, recursive: true});
  }
});
console.log(shard.length, 'GNU ERT files through the Node launcher,', failures, 'failed. Logs:', reports);
if (failures) process.exitCode = 1;
