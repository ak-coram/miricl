// node mirimacs/tests/files.mjs [build/mirimacs]
import assert from 'node:assert/strict';
import {chmod, mkdir, mkdtemp, readFile, readdir, rm, stat, utimes, writeFile} from 'node:fs/promises';
import {homedir, tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const {openEditor} = await import(pathToFileURL(path.join(site, 'host.mjs')));
const columns = 80, rows = 24;
const options = {target: 'node', image: path.join(site, 'mirimacs-node.wasm'), columns, rows};
const cwd = process.cwd();
const directory = await mkdtemp(path.join(tmpdir(), 'mirimacs-files-'));
const at = name => path.join(directory, name);
const disk = name => readFile(at(name), 'utf8');
const diskSeconds = async name => Math.floor((await stat(at(name))).mtimeMs / 1000);
let editor;
const send = (kind, value = '') => editor.dispatch(kind, value, columns, rows);
const command = async (key, name) => {
  await send('key', 'C-x');
  const frame = await send('key', key);
  if (name === undefined) return frame;
  await send('text', name);
  return send('key', 'RET');
};
const visit = name => command('C-f', name);
const save = () => command('C-s');
const complete = async prefix => {
  await send('text', prefix);
  return (await send('key', 'TAB')).echo;
};
const exported = async () => (await send('export')).text;
const visited = () => editor.vm.elispFunction('buffer-file-name')();
const modified = () => editor.vm.elispFunction('buffer-modified-p')();
const visitedSeconds = () => editor.vm.elispFunction('mirimacs-test-visited-seconds')();

try {
  await mkdir(at('sub'));
  const file = 'sub/one.txt';
  const original = '\ufeffα😀\r\nend';
  await writeFile(at(file), original);
  // Give the visit and the first save distinct times on a whole-second clock.
  await utimes(at(file), 946684800, 946684800);
  await chmod(at(file), 0o750);
  await writeFile(at('one.txt'), 'other');
  await writeFile(at('one.txt~'), 'backup');
  await writeFile(at('bad.txt'), Uint8Array.of(0x61, 0xc3));
  editor = await openEditor({...options, directory, file});
  const access = editor.vm.elispFunction('file-accessible-directory-p');
  assert.equal(access('/sub'), true);
  assert.equal(access('/sub/one.txt'), false);
  assert.equal(access('/no-such-directory'), false);
  if (process.platform !== 'darwin')
    assert.equal(editor.vm.elispFunction('file-name-case-insensitive-p')('~/.emacs'), process.platform === 'win32');
  assert.equal(editor.vm.elispFunction('expand-file-name')('~/.emacs'), '/.emacs');
  assert.deepEqual(editor.frame.lines.slice(0, 2), ['α😀', 'end']);
  assert.equal(visited(), '/sub/one.txt');
  assert.equal(modified(), false);
  assert.equal(await exported(), original);
  await editor.vm.evaluateElisp(await readFile(new URL('files.el', import.meta.url), 'utf8'),
    {file: '/tests/files.el', mode: 'native'});
  assert.equal(visitedSeconds(), await diskSeconds(file));

  await command('C-f');
  await send('text', '../');
  const choices = await send('key', 'TAB');
  assert.equal(choices.echo, 'Find file: ../');
  assert.ok(choices.windows?.some(win => win.mode.includes('*Completions*') &&
    win.lines.some(line => line.includes('one.txt')) && win.lines.some(line => line.includes('sub/'))));
  assert.ok(!(await send('key', 'C-g')).windows);
  assert.equal(visited(), '/sub/one.txt');
  await command('C-f');
  assert.equal(await complete('../su'), 'Find file: ../sub/');
  assert.equal(await complete('on'), 'Find file: ../sub/one.txt');
  await send('key', 'RET');
  assert.equal(visited(), '/sub/one.txt');
  await command('C-w');
  assert.equal(await complete('~/on'), 'Write file: ~/one.txt');
  await send('key', 'C-g');
  await command('b');
  assert.equal(await complete('*scr'), 'Switch to buffer: *scratch*');
  await send('key', 'RET');
  await save();
  assert.equal(await complete('/su'), 'File to save in: /sub/');
  await send('key', 'C-g');
  await command('k');
  assert.equal(await complete('one.t'), 'Kill buffer: one.txt');
  await send('key', 'C-g');
  await command('b', 'one.txt');
  await send('key', 'M-:');
  await send('text', '(current-thr)');
  await send('key', 'left');
  assert.equal((await send('key', 'TAB')).echo, 'Eval: (current-thread)');
  await send('key', 'C-g');

  await send('text', '界\n');
  assert.equal(await disk(file), original);
  await save();
  const written = '\ufeff界\r\nα😀\r\nend';
  assert.equal(await disk(file), written);
  assert.equal(modified(), false);
  const saved = await diskSeconds(file);
  assert.equal(visitedSeconds(), saved);
  if (process.platform !== 'win32') assert.equal((await stat(at(file))).mode & 0o777, 0o750);

  // Same basename in another directory is a separate buffer. Visiting
  // the first one again must keep its edits and its previous file state.
  await send('text', '!');
  assert.match((await visit('../one.txt')).mode, /one\.txt<2>/u);
  assert.equal(await exported(), 'other');
  await visit('/sub/./one.txt');
  const edited = '\ufeff界\r\n!α😀\r\nend';
  assert.equal(await exported(), edited);
  const external = written.replace('end', 'new');
  await writeFile(at(file), external);
  // Matching timestamps must not mask a change to the visited contents.
  await utimes(at(file), saved, saved);
  assert.match((await save()).echo, /changed on disk/iu);
  assert.equal(await disk(file), external);
  assert.equal(modified(), true);
  assert.equal(visitedSeconds(), saved);
  assert.equal(await exported(), edited);

  // Rejected writes must leave the buffer associated with the old file.
  assert.match((await command('C-w', '../bad.txt')).echo, /already exists/iu);
  assert.deepEqual(await readFile(at('bad.txt')), Buffer.of(0x61, 0xc3));
  assert.equal(visited(), '/sub/one.txt');
  await utimes(at(file), 946684800, 946684800);
  assert.match((await save()).echo, /changed on disk/iu);
  assert.equal(visitedSeconds(), saved);
  await command('C-w', 'copy.txt');
  assert.equal(await disk('sub/copy.txt'), edited);
  assert.equal(visited(), '/sub/copy.txt');
  assert.match((await visit('../bad.txt')).echo, /UTF-8/iu);
  assert.equal(await exported(), edited);
  assert.match((await visit('../.mirimacs/31.1/lisp/subr.el')).echo, /reserved/iu);
  assert.match((await command('C-w', '../.mirimacs')).echo, /reserved/iu);
  assert.equal(await exported(), edited);

  await visit('blank.txt');
  assert.equal(await exported(), '');
  assert.equal(visitedSeconds(), -1);
  await assert.rejects(() => stat(at('sub/blank.txt')), {code: 'ENOENT'});
  await save();
  assert.equal(await disk('sub/blank.txt'), '');
  assert.equal(visitedSeconds(), await diskSeconds('sub/blank.txt'));
  await send('text', 'a\r\nb\nc');
  await save();
  assert.equal(await disk('sub/blank.txt'), 'a\r\nb\nc');
  assert.deepEqual((await readdir(at('sub'))).sort(), ['blank.txt', 'copy.txt', 'one.txt']);

  // With native paths the launcher resolves names against the process
  // working directory. Reopen saved data in a fresh image via that mode.
  await editor.close();
  editor = null;
  process.chdir(at('sub'));
  editor = await openEditor({...options, file: 'copy.txt'});
  const config = path.join(homedir(), '.emacs');
  assert.equal(editor.vm.elispFunction('expand-file-name')('~/.emacs'),
    '/' + path.relative(path.parse(directory).root, config).split(path.sep).join('/'));
  assert.equal(await exported(), edited);
  await visit('../one.txt');
  await send('text', 'ok ');
  await save();
  assert.equal(await disk('one.txt'), 'ok other');
  await visit('/' + path.relative(path.parse(directory).root, at('sub/blank.txt')).split(path.sep).join('/'));
  assert.equal(await exported(), 'a\r\nb\nc');
  console.log('mirimacs file visits, UTF-8 saves, external edits and recovery passed.');
} finally {
  process.chdir(cwd);
  await editor?.close();
  await rm(directory, {recursive: true, force: true});
}
