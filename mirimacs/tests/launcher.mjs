// Exercise the built command and the offline npm installation away from the checkout.
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {copyFile, mkdir, mkdtemp, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';

const launcher = path.resolve(process.argv[2] ?? 'build/mirimacs/node.mjs');
const cwd = await mkdtemp(path.join(tmpdir(), 'mirimacs-launch-'));
const work = path.join(cwd, 'editor project');
const at = name => path.join(work, name);
const env = {...process.env, TMPDIR: work, TEMP: work, TMP: work, TERM: 'xterm-256color'};
if (process.platform === 'win32') {
  // An npm prefix can be on a different volume from the working directory.
  const key = Object.keys(env).find(name => name.toUpperCase() === 'PATH') ?? 'PATH';
  const drive = /^c:/iu.test(cwd) ? 'D:' : 'C:';
  env[key] = `${drive}\\npm bin;${env[key] ?? ''}`;
}
function run(args, status = 0) {
  const result = launcher.endsWith('.mjs')
    ? spawnSync(process.execPath, [launcher, ...args], {cwd, env, encoding: 'utf8'})
    : spawnSync(launcher, args, {cwd, env, encoding: 'utf8'});
  if (result.error) throw result.error;
  assert.equal(result.status, status, args.join(' ') + '\n' + result.stdout + result.stderr);
  return result;
}

try {
  assert.match(run(['--help']).stdout, /--node-arg.*\n[\s\S]*--directory/u);
  assert.match(run(['--version']).stdout, /mirimacs.*31\.1.*miricl/u);
  for (const dir of ['lib one', 'lib two', 'last', 'conf'])
    await mkdir(at(dir), {recursive: true});
  await copyFile(new URL('launcher.el', import.meta.url), at('lib one/mirimacs-test-launch.el'));
  await copyFile(new URL('script.el', import.meta.url), at('script.el'));
  await writeFile(at('one.txt'), 'a\r\nαbc');
  await writeFile(at('--batch'), 'literal');
  const result = run(['--node-arg', '--no-warnings', '--node-arg=--trace-warnings',
    '-Q', '-nw', '--batch', '--chdir', work, '--init-directory=conf',
    '-L', 'lib one', '--directory=lib two', '-L', path.delimiter + 'last', '--load=mirimacs-test-launch',
    '-f', 'mirimacs-test-launch', '--insert', 'one.txt', '--execute', '(princ (buffer-string))',
    '--eval=(message "diagnostic")', '--eval', "(require 'radix-tree)"]);
  assert.equal(result.stdout, 'loaded a\nαbc');
  assert.match(result.stderr, /diagnostic/u);
  assert.equal(run(['-batch', '--chdir=' + work, '--file', '--batch', '+2:3', '--visit=one.txt',
    '--eval', '(prin1 (list (buffer-name) (point) (buffer-live-p (get-buffer "--batch"))))']).stdout,
    '("one.txt" 5 t)');
  assert.equal(run(['--chdir', work, '--script', 'script.el', 'script argument']).stdout, 'script argument');
  assert.equal(run(['-x', at('script.el'), 'return status'], 17).stdout, 'return status');
  assert.equal(run(['--batch', at('one.txt'), '--eval', '(princ (buffer-string))']).stdout, 'a\nαbc');
  if (process.platform === 'win32') {
    const forward = at('one.txt').replaceAll('\\', '/');
    assert.equal(run(['--batch', '--visit=' + forward, '--eval', '(princ (buffer-string))']).stdout, 'a\nαbc');
    assert.equal(run(['--batch', 'editor project\\one.txt', '--eval', '(princ (buffer-string))']).stdout, 'a\nαbc');
  }
  assert.equal(run(['--kill', '--eval', '(princ "done")']).stdout, 'done');
  run(['--batch', '--eval', '(kill-emacs 18)'], 18);
  run(['--batch', '--chdir', work, '--', '--batch']);
  assert.match(run(['--batch', '--eval'], 1).stderr, /Missing argument/u);
  assert.match(run(['--batch', '--not-an-option'], 1).stderr, /Unknown option/u);
  assert.match(run(['--node-arg', 'invalid'], 1).stderr, /Node flag/u);
  console.log('mirimacs launcher, Node flags, command-line actions, scripts and exit statuses passed.');
} finally {await rm(cwd, {recursive: true, force: true});}
