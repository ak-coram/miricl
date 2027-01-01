// node mirimacs/tests/files.mjs [build/mirimacs]
import assert from 'node:assert/strict';
import {chmod, link, mkdir, mkdtemp, readFile, readdir, rm, stat, symlink, utimes, writeFile} from 'node:fs/promises';
import {homedir, tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const {openEditor} = await import(pathToFileURL(path.join(site, 'host.mjs')));
const columns = 80, rows = 24;
const options = {target: 'node', image: path.join(site, 'mirimacs-node.wasm'), columns, rows};
const cwd = process.cwd();
const sandbox = await mkdtemp(path.join(tmpdir(), 'mirimacs-files-'));
const directory = path.join(sandbox, 'mount');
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
const copy = (from, to, replace) => editor.filesystem.copyFile(from, to, replace, false, false, false, 0o600);
const execute = async name => {
  await send('key', 'M-x');
  await send('text', name);
  return send('key', 'RET');
};
const complete = async prefix => {
  await send('text', prefix);
  return (await send('key', 'TAB')).echo;
};
const exported = async () => (await send('export')).text;
const visited = () => editor.vm.elispFunction('buffer-file-name')();
const modified = () => editor.vm.elispFunction('buffer-modified-p')();
const visitedSeconds = () => editor.vm.elispFunction('mirimacs-test-visited-seconds')();
const visitedIdentity = () => editor.vm.elispFunction('mirimacs-test-visited-identity')();

try {
  await mkdir(directory);
  await mkdir(at('sub'));
  if (process.platform !== 'win32') {
    await writeFile(path.join(sandbox, 'outside'), 'unchanged');
    await symlink('..', at('parent'));
    await symlink('../outside', at('link'));
  }
  const file = 'sub/one.txt';
  const original = '\ufeffα😀\r\nend';
  await writeFile(at(file), original);
  // Give the visit and the first save distinct times on a whole-second clock.
  await utimes(at(file), 946684800, 946684800);
  await chmod(at(file), 0o750);
  await writeFile(at('one.txt'), 'other');
  await writeFile(at('one.txt~'), 'backup');
  await writeFile(at('append'), 'λ');
  await link(at('append'), at('other-link'));
  const before = await stat(at('append'));
  await writeFile(at('bad.txt'), Uint8Array.of(0x61, 0xc3));
  if (process.platform !== 'win32') await symlink(file, at('alias-copy'));
  editor = await openEditor({...options, directory, file});
  if (process.platform !== 'win32') {
    await symlink('/dev/null', at('device'));
    await assert.rejects(editor.filesystem.readDevice('/device', 1), {code: 'EACCES'});
    await assert.rejects(copy('/bad.txt', '/device', true), {code: 'EACCES'});
  }
  const access = editor.vm.elispFunction('file-accessible-directory-p');
  assert.equal(access('/sub'), true);
  assert.equal(access('/sub/one.txt'), false);
  assert.equal(access('/no-such-directory'), false);
  const newer = editor.vm.elispFunction('file-newer-than-file-p');
  assert.equal(newer('/one.txt', '/sub/one.txt'), true);
  assert.equal(newer('/sub/one.txt', '/one.txt'), false);
  if (process.platform !== 'darwin')
    assert.equal(editor.vm.elispFunction('file-name-case-insensitive-p')('~/.emacs'), process.platform === 'win32');
  assert.equal(editor.vm.elispFunction('expand-file-name')('~/.emacs'), '/.emacs');
  assert.deepEqual(editor.frame.lines.slice(0, 2), ['α😀', 'end']);
  assert.equal(visited(), '/sub/one.txt');
  assert.equal(modified(), false);
  assert.equal(await exported(), original);
  await editor.vm.evaluateElisp(await readFile(new URL('files.el', import.meta.url), 'utf8'),
    {file: '/tests/files.el', mode: 'native'});
  const after = await stat(at('append'));
  for (const key of ['uid', 'gid', 'mode', 'dev', 'ino', 'nlink']) assert.equal(after[key], before[key]);
  assert.equal(await disk('other-link'), 'λ😀');
  assert.equal(await disk('append-created'), 'λ');
  assert.deepEqual(await readFile(at('binary-copy')), await readFile(at('bad.txt')));
  assert.equal(await disk(file), original);
  if (process.platform !== 'win32')
    assert.equal(await readFile(path.join(sandbox, 'outside'), 'utf8'), 'unchanged');
  assert.equal(visitedSeconds(), await diskSeconds(file));

  const minibufferDepth = editor.vm.elispFunction('minibuffer-depth');
  await command('C-f');
  assert.equal(minibufferDepth(), 1);
  await send('text', '../');
  // An existing directory is an exact match. GNU completion offers
  // its children on the second TAB.
  assert.match((await send('key', 'TAB')).echo, /^Find file: \.\.\/ .*not unique/iu);
  const choices = await send('key', 'TAB');
  assert.ok(choices.windows?.some(win => win.mode.includes('*Completions*') &&
    win.lines.some(line => line.includes('one.txt')) && win.lines.some(line => line.includes('sub/'))));
  assert.ok(!(await send('key', 'C-g')).windows);
  // A partial prefix with no further common characters needs just one TAB.
  await command('C-f');
  await send('text', '../o');
  const partial = await send('key', 'TAB');
  assert.equal(partial.echo, 'Find file: ../o');
  assert.ok(partial.windows?.some(win => win.mode.includes('*Completions*') &&
    win.lines.some(line => line.includes('one.txt')) && win.lines.some(line => line.includes('other-link'))));
  assert.ok(!(await send('key', 'C-g')).windows);
  // The generated list must not prompt to discard unsaved changes.
  await command('k', '*Completions*');
  assert.equal(minibufferDepth(), 0);
  assert.equal(visited(), '/sub/one.txt');
  await command('C-f');
  assert.equal(await complete('../su'), 'Find file: ../sub/');
  assert.equal(await complete('on'), 'Find file: ../sub/one.txt');
  await send('key', 'RET');
  assert.equal(minibufferDepth(), 0);
  assert.equal(visited(), '/sub/one.txt');
  await command('C-w');
  assert.equal(await complete('~'), 'Write file: ~/');
  assert.equal(await complete('on'), 'Write file: ~/one.txt');
  assert.equal((await send('key', 'M-p')).echo, 'Write file: ../sub/one.txt');
  assert.equal((await send('key', 'M-n')).echo, 'Write file: ~/one.txt');
  await send('key', 'C-g');
  await command('b');
  assert.equal(await complete('*scr'), 'Switch to buffer: *scratch*');
  await send('key', 'RET');
  await save();
  assert.equal((await send('key', 'up')).echo, 'File to save in: ../sub/one.txt');
  assert.equal((await send('key', 'down')).echo, 'File to save in: ');
  assert.equal(await complete('/su'), 'File to save in: /sub/');
  await send('key', 'C-g');
  await command('k');
  assert.equal(await complete('one.t'), 'Kill buffer: one.txt');
  assert.equal((await send('key', 'M-p')).echo, 'Kill buffer: *scratch*');
  assert.equal((await send('key', 'M-n')).echo, 'Kill buffer: one.txt');
  await send('key', 'C-g');
  await command('b', 'one.txt');
  await send('key', 'M-:');
  await send('text', '(current-thr)');
  await send('key', 'left');
  assert.equal((await send('key', 'TAB')).echo, 'Eval: (current-thread)');
  await send('key', 'C-g');

  await send('text', '界\n');
  assert.equal(await disk(file), original);
  await command('k');
  assert.match((await send('key', 'RET')).echo, /Discard unsaved changes/u);
  await send('key', 'C-g');
  assert.equal(visited(), '/sub/one.txt');
  assert.equal(modified(), true);
  await save();
  const written = '\ufeff界\r\nα😀\r\nend';
  assert.equal(await disk(file), written);
  assert.equal(modified(), false);
  const saved = await diskSeconds(file);
  assert.equal(visitedSeconds(), saved);
  if (process.platform !== 'win32') assert.equal((await stat(at(file))).mode & 0o777, 0o750);

  // Same basename in another directory is a separate buffer. Visiting
  // the first one again must keep its edits and its previous file state.
  const visitedName = editor.vm.elispFunction('mirimacs-test-visited-name');
  await send('text', '!');
  assert.match((await visit('../one.txt')).mode, /one\.txt<>/u);
  assert.equal(visitedName('/sub/one.txt'), 'one.txt</sub>');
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
  assert.equal(visitedName('/sub/one.txt'), 'one.txt</sub>');
  assert.equal(visitedName('/one.txt'), 'one.txt<>');
  await utimes(at(file), 946684800, 946684800);
  assert.match((await save()).echo, /changed on disk/iu);
  assert.equal(visitedSeconds(), saved);
  await command('C-w', 'copy.txt');
  assert.equal(await disk('sub/copy.txt'), edited);
  assert.equal(visited(), '/sub/copy.txt');
  assert.equal(visitedIdentity(), true);
  assert.equal(visitedName('/sub/copy.txt'), 'copy.txt');
  assert.equal(visitedName('/one.txt'), 'one.txt');
  assert.match((await visit('../bad.txt')).echo, /UTF-8/iu);
  assert.equal(await exported(), edited);
  // A file in the mount cannot supply a missing private library.
  const shadow = '.mirimacs/31.1/lisp/host-only.el';
  await mkdir(path.dirname(at(shadow)), {recursive: true});
  await writeFile(at(shadow), 'outside the catalog');
  assert.match((await visit('../' + shadow)).echo, /reserved/iu);
  assert.match((await command('C-w', '../.mirimacs')).echo, /reserved/iu);
  assert.equal(await exported(), edited);

  await visit('blank.txt');
  assert.equal(await exported(), '');
  assert.equal(visitedSeconds(), -1);
  assert.equal(visitedIdentity(), true);
  await assert.rejects(() => stat(at('sub/blank.txt')), {code: 'ENOENT'});
  await save();
  assert.equal(await disk('sub/blank.txt'), '');
  assert.equal(visitedSeconds(), await diskSeconds('sub/blank.txt'));
  assert.equal(visitedIdentity(), true);
  await send('text', 'a\r\nb\nc');
  await save();
  assert.equal(await disk('sub/blank.txt'), 'a\r\nb\nc');
  assert.deepEqual((await readdir(at('sub'))).sort(), ['blank.txt', 'copy.txt', 'one.txt']);

  await send('key', 'C-a');
  await send('key', 'C-SPC');
  await send('key', 'C-e');
  assert.equal((await execute('write-region')).echo, 'Write region to file: ');
  await send('text', '/part.txt');
  await send('key', 'RET');
  assert.equal(await disk('part.txt'), 'c');
  assert.equal((await execute('rename-file')).echo, 'Rename file: ');
  await send('text', '/part.');
  assert.equal((await send('key', 'RET')).echo, 'Rename file: /part.');
  assert.equal(minibufferDepth(), 1);
  assert.equal(await complete('t'), 'Rename file: /part.txt');
  assert.equal((await send('key', 'RET')).echo, 'Rename /part.txt to file: ');
  await send('text', '/one.txt');
  assert.match((await send('key', 'RET')).echo, /already exists/iu);
  await send('key', 'C-g');
  assert.equal(await disk('one.txt'), 'other');
  await execute('rename-file');
  await send('text', '/part.txt');
  await send('key', 'RET');
  await send('text', '/moved');
  await send('key', 'RET');
  await assert.rejects(() => stat(at('part.txt')), {code: 'ENOENT'});
  assert.equal(await disk('moved'), 'c');
  // C-u requests KEEP-TIME even when a separate overwrite prompt follows.
  await utimes(at('moved'), 946684800, 946684800);
  await writeFile(at('copied'), 'old');
  await send('key', 'C-u');
  assert.equal((await execute('copy-file')).echo, 'Copy file: ');
  await send('text', '/moved');
  assert.equal((await send('key', 'RET')).echo, 'Copy /moved to file: ');
  await send('text', '/copied');
  assert.match((await send('key', 'RET')).echo, /already exists/iu);
  await send('text', 'yes');
  await send('key', 'RET');
  assert.equal(await disk('copied'), 'c');
  assert.equal(await diskSeconds('copied'), 946684800);
  assert.equal(visited(), '/sub/blank.txt');
  if (process.platform !== 'win32') {
    await execute('set-file-modes');
    await send('text', '../copied');
    assert.match((await send('key', 'RET')).echo, /File modes/u);
    await send('text', 'u=rw,go=');
    await send('key', 'RET');
    assert.equal((await stat(at('copied'))).mode & 0o777, 0o600);
  }

  // A file visit should load GNU python.el and fontify on the first display.
  const python = "def greet(name):\n    # Salute\n    return 'Hi ' + name\n";
  await writeFile(at('hello.py'), python);
  const sample = await visit('../hello.py');
  assert.match(sample.mode, /hello\.py.*Python/u);
  assert.deepEqual(sample.faces?.[0], [
    0, 3, 'font-lock-keyword-face', 4, 9, 'font-lock-function-name-face',
  ]);
  assert.ok(sample.faces[1].includes('font-lock-comment-face'));
  assert.ok(sample.faces[2].includes('font-lock-string-face'));
  assert.equal(visited(), '/hello.py');
  assert.equal(modified(), false);
  assert.equal(await exported(), python);

  await mkdir(at('listing'));
  await writeFile(at('listing/entry.txt'), 'directory entry');
  await command('d');
  assert.equal(await complete('lis'), 'Dired (directory): listing/');
  const listing = await send('key', 'RET');
  assert.match(listing.mode, /Dired by name/u);
  assert.ok(listing.lines.some(line => line.endsWith('entry.txt') && !line.includes('Unk  0  0000')));
  await send('key', 'C-u');
  await command('4');
  await send('key', 'd');
  await send('text', '-al');
  await send('key', 'RET');
  assert.equal((await send('key', 'M-p')).echo, 'Dired in other window (directory): listing/');
  await send('key', 'C-g');
  await send('key', 'C-u');
  await command('d');
  assert.equal((await send('key', 'up')).echo, 'Dired listing switches: -al');
  await send('key', 'C-g');
  const entry = '/listing/entry.txt';
  assert.ok(editor.vm.elispFunction('dired-goto-file')(entry));
  await send('key', 'm');
  assert.ok((await send('key', 'g')).lines.some(line => /^\*.*entry\.txt$/u.test(line)));
  await send('key', 'p');
  await send('key', 'u');
  assert.match((await send('key', 's')).mode, /Dired by date/u);
  assert.ok(editor.vm.elispFunction('dired-goto-file')(entry));
  assert.match((await send('key', 'H')).echo, /Hardlink/u);
  await send('text', 'additional-name');
  assert.match((await send('key', 'RET')).echo, /1 file done/u);
  assert.equal((await stat(at('listing/entry.txt'))).nlink, 2);
  assert.equal(await disk('listing/additional-name'), 'directory entry');
  await send('key', 'g');
  const extra = '/listing/additional-name';
  for (const [prefix, finish] of [['draft-', 'C-k'], ['final-', 'C-c']]) {
    assert.ok(editor.vm.elispFunction('dired-goto-file')(extra));
    await send('key', 'C-x');
    assert.match((await send('key', 'C-q')).mode, /Editable Dired/u);
    await send('text', prefix);
    await send('key', 'C-c');
    assert.match((await send('key', finish)).mode, /Dired by date/u);
  }
  assert.deepEqual((await readdir(at('listing'))).sort(), ['entry.txt', 'final-additional-name']);
  assert.equal(await disk('listing/final-additional-name'), 'directory entry');
  assert.ok(editor.vm.elispFunction('dired-goto-file')(entry));
  await send('key', 'RET');
  assert.equal(visited(), entry);
  assert.equal(await exported(), 'directory entry');
  assert.match((await visit('/listing/')).mode, /Dired/u);
  if (process.platform !== 'win32') {
    await symlink('sub/one.txt', at('alias'));
    assert.equal(newer('/alias', '/sub/one.txt'), false);
    assert.equal(newer('/sub/one.txt', '/alias'), false);
    await visit('/alias');
    assert.equal(visitedIdentity(), true);
    assert.equal(visitedSeconds(), await diskSeconds('sub/one.txt'));
    assert.equal(editor.vm.elispFunction('verify-visited-file-modtime')(), true);
  }

  const menu = await execute('buffer-menu');
  assert.match(menu.mode, /Buffer Menu/u);
  assert.ok(menu.lines.some(line => line.includes('hello.py')));
  const ibuffer = await execute('ibuffer');
  assert.match(ibuffer.mode, /IBuffer/u);
  assert.ok(ibuffer.lines.some(line => line.includes('hello.py')));

  await visit('/wide.txt');
  const wide = await send('text', 'x'.repeat(columns + 30));
  assert.equal(editor.vm.elispFunction('window-hscroll')(), columns + 30 - wide.column);
  await send('key', 'C-a');
  assert.equal(editor.vm.elispFunction('window-hscroll')(), 0);

  // Another buffer can claim the name while the discard prompt is open.
  assert.match((await command('k', 'wide.txt')).echo, /Discard unsaved changes/u);
  editor.vm.elispFunction('rename-buffer')('renamed');
  editor.vm.elispFunction('append-to-buffer')('wide.txt', 1, 2);
  await send('text', 'yes');
  await send('key', 'RET');
  assert.equal(visitedName('/wide.txt'), false);
  assert.equal(editor.vm.elispFunction('kill-buffer')('wide.txt'), true);

  // C-x C-s must preserve the bytes of a binary visit, including CRLF.
  const binary = Buffer.of(0x61, 0, 0xc3, 0xa9, 13, 10, 0xff);
  const editedBinary = Buffer.concat([Buffer.from('!'), binary]);
  await writeFile(at('display.bin'), binary);
  await visit('/display.bin');
  await send('text', '!');
  await save();
  assert.deepEqual(await readFile(at('display.bin')), editedBinary);
  assert.equal(modified(), false);
  assert.equal(visitedIdentity(), true);
  assert.equal(editor.vm.elispFunction('mirimacs-test-binary-listing')(), true);
  await save();
  assert.equal(modified(), true);
  assert.deepEqual(await readFile(at('display.bin')), editedBinary);

  // The display's C-x C-s adapter must preserve the handler's representation
  // and compare against its previous output on subsequent saves.
  await writeFile(at('display.marked'), '!abc');
  await visit('/display.marked');
  assert.equal(await exported(), 'abc');
  await send('text', 'd');
  await save();
  assert.equal(await disk('display.marked'), '!dabc');
  assert.equal(modified(), false);
  assert.equal(visitedIdentity(), true);
  await send('text', 'e');
  await writeFile(at('display.marked'), '!abcd');
  assert.match((await save()).echo, /changed on disk/iu);
  assert.equal(modified(), true);
  assert.equal(await disk('display.marked'), '!abcd');
  await writeFile(at('display.marked'), '!dabc');
  await save();
  assert.equal(await disk('display.marked'), '!deabc');

  // With native paths the launcher resolves names against the process
  // working directory. Reopen saved data in a fresh image via that mode.
  await editor.close();
  editor = null;
  process.chdir(at('sub'));
  editor = await openEditor({...options, file: 'copy.txt'});
  await editor.vm.evaluateAsync(await readFile(new URL('elw.lisp', import.meta.url), 'utf8'),
    {source: '/tests/elw.lisp', eof: true});
  if (process.platform !== 'win32') {
    // The same link now resolves inside the mount. Only an explicit
    // replacement may copy a regular file to the null device.
    await assert.rejects(copy(at('bad.txt'), at('device'), false), {code: 'EEXIST'});
    await assert.rejects(copy(at('device'), at('from-device'), true), /regular file/u);
    if (editor.filesystem.access('/dev/zero', 0))
      await assert.rejects(copy(at('bad.txt'), '/dev/zero', true), /regular file/u);
    await copy(at('bad.txt'), at('device'), true);
    assert.equal((await editor.filesystem.readDevice(at('device'), -1)).length, 0);
    if (editor.filesystem.access('/dev/urandom', 0))
      await assert.rejects(editor.filesystem.readDevice('/dev/urandom', -1), /end offset/u);
    await editor.vm.evaluateElisp(await readFile(new URL('devices.el', import.meta.url), 'utf8'),
      {file: '/tests/devices.el', mode: 'native'});
  }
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
  await rm(sandbox, {recursive: true, force: true});
}
