// The selector uses the real Lisp options, and the installer exercises the
// platform archive tool with a small local fixture. No GUI or network.
import assert from 'node:assert/strict';
import {execFileSync} from 'node:child_process';
import {createHash} from 'node:crypto';
import {copyFile, mkdir, mkdtemp, readFile, readdir, rm, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {desktopOptions} from '../../scripts/mirimacs-options.mjs';
import {desktopPaths, desktopRequest, desktopRuntime} from '../desktop-launch.mjs';

const source = await readFile(new URL('../command-line.el', import.meta.url), 'utf8');
const options = desktopOptions(source);
const request = (...args) => desktopRequest(args, options);
for (const key of ['-nw', '-no-window-system', '--no-window-s', '--batch', '-batch', '--bat',
  '--lsp', '--stdio', '--clientProcessId',
  '--script', '-x', '--kill', '--version', '--help', '-h', '--mcp', '--daemon', '--daemon=work', '--client']) {
  assert.equal(request('-Q', key, 'file'), null, key);
}
for (const args of [['--no-'], ['--chdir'], ['--quick=oops'], ['--profile-directory'],
  ['--profile-directory='], ['--file', '-nw', '--batch']]) {
  assert.equal(request(...args), null, JSON.stringify(args));
}
const actions = ['-L', '-nw', '--ev', '--batch', '-f', 'foo', '--file=--kill', '--visit', '--version',
  '--', '-nw', '--batch', '--profile-directory', '--remote-debugging-port=1'];
assert.deepEqual(request(...actions).args, actions);
const listeners = ['--swank', '--slynk-port=4006', '--lsp-port', '4012', '--file', '--lsp'];
assert.deepEqual(request(...listeners).args, listeners);
assert.equal(request(...listeners, '-nw'), null);
assert.deepEqual(request('--profile-directory', 'work λ', ...actions), {directory: 'work λ', args: actions});
assert.equal(request('--profile-directory=personal').directory, 'personal');
assert.equal(request('--profile-d', 'work').directory, 'work');
assert.equal(request('--file', '--profile-directory', 'file').directory, undefined);
assert.equal(request('--', '--profile-directory=personal').directory, undefined);

const linux = {platform: 'linux', home: '/home/user', cwd: '/tmp/work', env: {
  XDG_DATA_HOME: '/data', XDG_CONFIG_HOME: 'relative', XDG_STATE_HOME: '', XDG_CACHE_HOME: '/cache',
}};
const paths = desktopPaths(undefined, linux);
assert.deepEqual(paths.profile, {
  data: '/data/mirimacs/browser', config: '/home/user/.config/mirimacs/browser',
  state: '/home/user/.local/state/mirimacs/browser', cache: '/cache/mirimacs/browser',
});
const custom = desktopPaths('work λ', linux);
assert.equal(custom.cache, paths.cache);
for (const dir of Object.values(custom.profile)) assert.equal(path.posix.dirname(dir), '/tmp/work/work λ');
const mac = desktopPaths(undefined, {platform: 'darwin', home: '/Users/user', env: {}});
assert.ok(mac.profile.data.startsWith('/Users/user/Library/Application Support/mirimacs/Browser/'));
assert.ok(mac.profile.cache.startsWith('/Users/user/Library/Caches/mirimacs/'));
const windows = desktopPaths(undefined, {platform: 'win32', home: 'C:/Users/user', env: {LOCALAPPDATA: 'D:/Local'}});
assert.equal(windows.profile.data, path.win32.normalize('D:/Local/mirimacs/Browser/Data'));

const root = await mkdtemp(path.join(tmpdir(), 'mirimacs bootstrap λ '));
try {
  // Simulate the packaged site. A bad profile must surface a diagnostic
  // before runtime acquisition, even without an attached terminal.
  const launcher = path.join(root, 'desktop-launch.mjs');
  await copyFile(new URL('../desktop-launch.mjs', import.meta.url), launcher);
  const {launchDesktop} = await import(pathToFileURL(launcher));
  const display = process.env.DISPLAY, flags = process.execArgv;
  try {
    process.env.DISPLAY = 'test';
    process.execArgv = ['--no-warnings', '--'];
    for (const key of ['-nw', '--batch', '--kill', '--mcp', '--lsp']) assert.equal(await launchDesktop([key]), false);
    await writeFile(path.join(root, 'desktop-options.json'), JSON.stringify(options));
    const profile = path.join(root, 'profile');
    assert.equal(await launchDesktop(['--profile-directory', profile, '-nw']), false);
    await assert.rejects(launchDesktop(['--profile-directory', profile]), /--node-arg/);
    process.execArgv = ['--'];
    await writeFile(profile, 'not a directory', {flag: 'wx'});
    await assert.rejects(launchDesktop(['--profile-directory', profile]), /profile.*\nUse mirimacs -nw/);
  } finally {
    process.execArgv = flags;
    if (display === undefined) delete process.env.DISPLAY;
    else process.env.DISPLAY = display;
  }

  const cache = path.join(root, 'cache'), name = 'nwjs-test', executable = 'example';
  await mkdir(path.join(root, name));
  await writeFile(path.join(root, name, executable), 'fixture', {mode: 0o755});
  execFileSync('tar', ['-czf', 'fixture.tar.gz', name], {cwd: root});
  const bytes = await readFile(path.join(root, 'fixture.tar.gz'));
  const url = 'data:application/gzip;base64,' + bytes.toString('base64');
  const checksum = createHash('sha256').update(bytes).digest('hex');
  const spec = {name, executable, checksum, url};
  await assert.rejects(desktopRuntime(cache, {...spec, checksum: '0'.repeat(64)}), /checksum mismatch/);
  assert.deepEqual(await readdir(cache), []);
  await assert.rejects(desktopRuntime(cache, {...spec, executable: 'missing'}), {code: 'ENOENT'});
  const first = await Promise.all([desktopRuntime(cache, spec), desktopRuntime(cache, spec)]);
  assert.equal(first[0], first[1]);
  assert.equal(await readFile(first[0], 'utf8'), 'fixture');
  assert.equal(await desktopRuntime(cache, {...spec, url: 'unavailable'}), first[0]);
  assert.deepEqual(await readdir(cache), [name]);
} finally {
  await rm(root, {recursive: true, force: true});
}
console.log('mirimacs desktop selection, profiles, archive verification and concurrent installation passed.');
