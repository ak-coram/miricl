// Use only on disposable runners. The terminal launcher has the same
// access to local files and subprocesses as the user who starts it.
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {closeSync, copyFileSync, mkdirSync, mkdtempSync, openSync, rmSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {dirname, join, resolve} from 'node:path';
import {inventory, shardFiles} from './ert-suite.mjs';

const [site, index, total] = process.argv.slice(2);
const {files, suites} = inventory();
const shard = shardFiles(suites, Number(index), Number(total));
assert(shard.length, 'Empty Node ERT shard');
const launcher = resolve(site, 'node.mjs');
const setup = join(import.meta.dirname, 'ert-suite.el');
const reports = resolve('build', 'mirimacs-node-ert-' + index);
let failures = 0;
for (const file of shard) {
  const directory = mkdtempSync(join(tmpdir(), 'mirimacs-node-ert-'));
  const log = join(reports, file + '.log');
  console.log(file);
  try {
    // Some tests write next to the file being loaded. Give each invocation
    // a fresh copy of the exact fixtures mounted by the browser suite.
    for (const name of files) {
      const target = join(directory, name);
      mkdirSync(dirname(target), {recursive: true});
      copyFileSync(join('miriel/upstream', name), target);
    }
    mkdirSync(dirname(log), {recursive: true});
    const fd = openSync(log, 'w');
    try {
      const result = spawnSync(process.execPath, [launcher, '-Q', '--batch',
        '-l', setup, '-l', join(directory, file), '-f', 'ert-run-tests-batch-and-exit'], {
        cwd: join(directory, 'test'),
        env: {PATH: process.env.PATH, HOME: '/nonexistent', TMPDIR: directory, LANG: 'C'},
        stdio: ['ignore', fd, fd],
        timeout: Number(process.env.EMACS_TEST_TIMEOUT ?? 0) * 1000, killSignal: 'SIGKILL',
      });
      if (result.error || result.status !== 0) {
        failures++;
        console.error(file, result.error?.message ?? result.signal ?? 'exit ' + result.status);
      }
    } finally {closeSync(fd);}
  } finally {rmSync(directory, {force: true, recursive: true});}
}
console.log(shard.length, 'GNU ERT files through the Node launcher,', failures, 'failed. Logs:', reports);
if (failures) process.exitCode = 1;
