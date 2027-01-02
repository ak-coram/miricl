// The ordinary adapter test needs no display. The desktop CI job also
// exercises the packaged launcher and its pinned NW.js in a fresh profile.
import assert from 'node:assert/strict';
import {spawn, spawnSync} from 'node:child_process';
import {once} from 'node:events';
import {appendFile, copyFile, cp, mkdir, mkdtemp, readFile, realpath, rm, writeFile} from 'node:fs/promises';
import {createServer} from 'node:http';
import {homedir, tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {launcherTimeouts} from '../../tests/launcher-fixture.mjs';

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const cwd = process.cwd();
const directory = await mkdtemp(path.join(await realpath(tmpdir()), 'mirimacs display '));
const trace = path.join(directory, 'startup.log');
try {
  if (process.argv[3] === 'nw') await testWindow();
  else await testAdapter();
} finally {
  process.chdir(cwd);
  await rm(directory, {recursive: true, force: true});
}

function initTrace(dir, file = dir + '/init.el') {
  return dir + '/early-init.el\nbefore\n' + file + '\n' + dir + '/elpa\nafter\n';
}

// Use the same private home for the terminal launcher and the desktop adapter.
// Put a marker in every candidate, including the GNU files we must never run.
async function testStartup() {
  process.env.HOME = process.env.USERPROFILE = directory;
  assert.equal(homedir(), directory);
  const marker = name => copyFile(new URL('user-init.el', import.meta.url), path.join(directory, name));
  async function config(name) {
    await mkdir(path.join(directory, name), {recursive: true});
    await marker(name + '/early-init.el');
    await marker(name + '/init.el');
  }
  async function check(args, expected = '', status = 0) {
    await writeFile(trace, '');
    const result = spawnSync(process.execPath, [path.join(site, 'node.mjs'), '-nw', ...args],
      {cwd: directory, timeout: launcherTimeouts.exit, encoding: 'utf8'});
    if (result.error) throw result.error;
    const report = args.join(' ') + '\n' + result.stdout + result.stderr;
    assert.equal(result.status, status, report);
    assert.equal(await readFile(trace, 'utf8'), expected, report);
  }
  await marker('.emacs');
  await config('.emacs.d');
  await check(['--kill']);
  await marker('.mirimacs');
  await config('.mirimacs.d');
  await config('personal');
  await check(['--kill'], initTrace('.mirimacs.d', '.mirimacs'));
  await check(['--init-directory', 'personal', '--kill'], initTrace('personal'));
  for (const flag of ['-q', '-Q', '--no-init-file', '--quick']) await check([flag, '--kill']);
  await check(['--batch']);
  await copyFile(new URL('script.el', import.meta.url), path.join(directory, 'script.el'));
  await check(['--script', 'script.el', 'argument']);
  await check(['-x', 'script.el', 'argument'], '', 17);
  await rm(path.join(directory, '.mirimacs'));
}

async function testAdapter() {
  await testStartup();
  const {desktop} = await import(pathToFileURL(path.join(site, 'desktop.mjs')));
  const file = path.join(directory, 'notes.txt');
  await writeFile(file, 'original');
  const attach = desktop({args: ['--chdir', directory, 'notes.txt'], program: path.join(site, 'node.mjs')});
  let frame, error, colors, copied = '';
  let compilingInit = false, choices;
  const clipboard = {
    set(text, type) {assert.equal(type, 'text'); copied = text;},
    get(type) {assert.equal(type, 'text'); return copied;},
  };
  const send = attach({clipboard, receive(data) {
    if (data.error) error = data.error;
    if (data.frame) frame = data.frame;
    if (data.frame?.colors) colors = data.frame.colors;
    if (data.kind === 'redisplay' && /^Compiling .*\/init\.el\W*$/u.test(data.frame.echo))
      compilingInit = true;
    if (data.kind === 'redisplay' && data.frame.echo.includes('Choose:')) choices = data.frame;
  }});
  async function input(kind, value = '') {
    await send({kind, value, columns: 84, rows: 24});
    assert.ifError(error);
  }
  await input('start');
  // The earlier launches used ~/.mirimacs, so ~/.mirimacs.d/init.el is still cold.
  assert.ok(compilingInit, 'Show compilation of init.el before startup finishes');
  assert.equal(await readFile(trace, 'utf8'), initTrace('.mirimacs.d'));
  assert.match(frame.mode, /notes\.txt/u);
  assert.equal(frame.lines[0], 'original');
  assert.equal(frame.font, '16px monospace');
  async function command(name) {
    await input('key', 'M-x');
    await input('text', name);
    await input('key', 'RET');
  }
  await command('set-frame-font');
  await input('text', 'bold 18px monospace');
  await input('key', 'RET');
  assert.equal(frame.font, 'bold 18px monospace', frame.echo);
  await command('mirimacs-test-choices');
  assert.equal(frame.echo, '[2] Choose: One \nOne\nTwo\n');
  assert.equal(choices?.echo, frame.echo);
  assert.equal(choices.lines[0], 'original');
  assert.equal(frame.column, '[2] Choose: One'.length);
  assert.equal(frame.echoHeight, 3);
  const choice = frame.echo.indexOf('\n') + 1;
  assert.ok(frame.echoFaces.some((value, i, runs) =>
    value === choice && runs[i + 1] === choice + 3 && runs[i + 2][1]));
  await input('key', 'RET');
  assert.equal(frame.echo, 'Read One');
  assert.equal(frame.echoHeight ?? 1, 1);
  const initial = colors;
  assert.equal(colors.text, '#000000');
  assert.equal(colors.background, '#ffffff');
  assert.equal(colors['font-lock-comment-face'], '#b22222'); // GNU's light, true-color Firebrick.
  for (const face of ['mode-line', 'mode-line-inactive']) {
    assert.ok(colors[face] && colors[face + '-text']);
    assert.notEqual(colors[face], colors[face + '-text']);
  }
  await input('key', 'C-s');
  await input('text', 'gin');
  assert.deepEqual(frame.faces[0].slice(0, 2), [3, 6]);
  assert.match(frame.faces[0][2][1], /^#[a-f0-9]{6}$/iu);
  await input('key', 'C-g');
  assert.equal(frame.column, 0);
  assert.ok(!frame.faces?.[0]?.length);
  await input('key', 'C-x');
  await input('key', 'b');
  await input('text', '*scratch*');
  await input('key', 'RET');
  assert.equal(frame.lines.join('\n'), ';; Die Grenzen meiner Sprache bedeuten die Grenzen meiner Welt.\n\n');
  assert.equal(frame.row, 2);
  async function theme(name) {
    await command(name);
    await input('text', 'wombat');
    await input('key', 'RET');
  }
  await theme('load-theme');
  assert.equal(colors.background, '#242424', frame.echo);
  assert.equal(colors.text, '#f6f3e8');
  assert.notEqual(colors['font-lock-comment-face'], initial['font-lock-comment-face']);
  await theme('disable-theme');
  for (const key of ['text', 'background', 'font-lock-comment-face', 'mode-line', 'mode-line-text'])
    assert.equal(colors[key], initial[key], key);
  for (const key of ['C-h', 'k', 'M-w']) await input('key', key);
  assert.match(frame.mode, /\*scratch\*/u);
  const help = frame.windows?.find(win => win.mode.includes('*Help*'));
  assert.ok(help, frame.echo);
  assert.match(help.lines.join('\n'), /M-w.*kill-ring-save/u);
  for (const face of ['mode-line', 'mode-line-inactive'])
    assert.notEqual(colors[face], colors[face + '-text']);
  await input('key', 'C-x');
  await input('key', '1');
  await input('key', 'C-x');
  await input('key', 'b');
  await input('text', 'notes.txt');
  await input('key', 'RET');
  await input('key', 'x');
  assert.equal(frame.lines[0], 'xoriginal');
  await input('key', 'C-SPC');
  await input('key', 'C-e');
  await input('key', 'M-w');
  assert.equal(copied, 'original');
  copied = ' λ';
  await input('key', 'C-y');
  assert.equal(frame.lines[0], 'xoriginal λ');
  await input('close');
  assert.match(frame.echo, /unsaved/iu);
  await input('text', 'yes');
  await input('key', 'RET');
  assert.equal(frame.quit, true);
  assert.equal(await readFile(file, 'utf8'), 'original');
  console.log('Terminal and desktop startup, file visit, scratch, input and close confirmation passed.');
}

async function testWindow() {
  // The searchable text exists only after JavaScript runs in the guest.
  const server = createServer((request, response) => {
    response.writeHead(200, {'Content-Type': 'text/html; charset=utf-8'});
    if (request.url === '/linked') return response.end('<!doctype html><title>Followed</title>');
    response.end(`<!doctype html><title>Fixture</title>
      <a href="/linked">Follow</a>
      <form><input name="number" value="2"><button>Submit</button></form>
      <main></main><script>
      const form = document.forms[0];
      form.onsubmit = event => {
        event.preventDefault();
        document.querySelector('main').innerHTML =
          '<p style="height:150vh">quokka</p>'.repeat(Number(form.elements.number.value));
      };
      if ([typeof require, typeof process, typeof nw].every(kind => kind === 'undefined'))
        document.title = 'Isolated';
      </script>`);
  });
  server.listen(0, '127.0.0.1');
  await once(server, 'listening');
  try {
    // Instrument only this test's private copy. Drive the actual renderer
    // without an application test API or a remote debugging connection.
    const app = path.join(directory, 'app'), result = path.join(directory, 'result');
    await cp(site, app, {recursive: true});
    const url = 'http://127.0.0.1:' + server.address().port + '/';
    await writeFile(path.join(app, 'nw/check.js'), '(' + exerciseWindow + ')(...' +
      JSON.stringify([url, result, launcherTimeouts.ready, cwd]) + ');');
    await appendFile(path.join(app, 'nw/index.html'), '<script src="./check.js"></script>');
    // Keep an initial runtime download outside the GUI watchdog.
    const {desktopRuntime, desktopPaths} = await import(pathToFileURL(path.join(app, 'desktop-launch.mjs')));
    await desktopRuntime(desktopPaths().cache);
    const child = spawn(process.execPath, [path.join(app, 'node.mjs'),
      '--profile-directory', path.join(directory, 'profile'), '-Q',
      '--load', path.resolve('mirimacs/tests/page.el')],
      {cwd: directory, stdio: 'inherit', timeout: launcherTimeouts.exit, killSignal: 'SIGKILL'});
    const [code, signal] = await once(child, 'exit');
    assert.equal(code, 0, 'NW.js exited with ' + (signal ?? code));
    const status = await readFile(result, 'utf8');
    assert.equal(status, 'passed', status);
    console.log('NW.js live browsing, Isearch, page REPLs, servers, Eglot, DevTools and teardown passed.');
  } finally {
    server.close();
    server.closeAllConnections();
  }
}

async function exerciseWindow(url, result, timeout, root) {
  const input = document.getElementById('input');
  const mode = () => document.getElementById('mode').textContent;
  const echo = () => document.getElementById('echo').textContent;
  const tools = () => new Promise(resolve =>
    chrome.windows.getAll({populate: true, windowTypes: ['devtools']}, resolve));
  async function wait(label, ready) {
    const end = Date.now() + timeout;
    while (!await ready()) {
      if (Date.now() > end || document.body.dataset.state === 'failed' ||
          /Page Eglot connection failed|Missing page REPL|Active REPL after page reload|Unexpected Clojure page prompts/u.test(echo()))
        throw Error('Waiting for ' + label + ' in ' + mode() + ' / ' + echo());
      await new Promise(resolve => setTimeout(resolve, 30));
    }
  }
  function key(key, modifiers) {
    input.focus();
    if (input.dispatchEvent(new KeyboardEvent('keydown', {key, cancelable: true, ...modifiers})))
      throw Error('Editor missed key ' + key);
  }
  const ctrl = keyName => key(keyName, {ctrlKey: true});
  function text(value) {
    input.value = value;
    input.dispatchEvent(new Event('input'));
  }
  function command(name) {
    key('x', {altKey: true});
    text(name);
    key('Enter');
  }
  try {
    await wait('editor', () => document.body.dataset.state === 'ready');
    if (document.querySelector('header').getClientRects().length ||
        document.getElementById('editor').getBoundingClientRect().top !== 0)
      throw Error('The desktop editor should fill the window without browser controls');
    command('browse-url');
    await wait('URL prompt', () => /URL/iu.test(echo()));
    ctrl('a');
    ctrl('k');
    text(url);
    key('Enter');
    const guest = () => document.querySelector('webview');
    const visible = () => mode().includes('Isolated') &&
      guest()?.checkVisibility({visibilityProperty: true}) && guest().clientHeight > 0;
    await wait('visible isolated guest', visible);
    const page = guest();
    const run = code => new Promise(resolve => page.executeScript({code}, values => resolve(values?.[0])));
    await run('document.querySelector("a").click()');
    await wait('ordinary link', () => mode().includes('Followed'));
    if (guest() !== page || await run('location.href') !== url + 'linked')
      throw Error('Link did not navigate the same guest');
    ctrl('c');
    ctrl('b');
    await wait('back to form', visible);
    if (guest() !== page || await run('location.href') !== url)
      throw Error('Back did not restore the original page');
    await run('document.querySelector("button").click()');
    ctrl('s');
    text('quokka');
    await wait('Isearch', () => echo().includes('quokka') && echo().includes('[1/2]'));
    ctrl('s');
    await wait('repeated search', () => echo().includes('[2/2]'));
    ctrl('r');
    await wait('reverse search', () => echo().includes('[1/2]'));
    key('Enter');
    command('mirimacs-test-page-runtimes');
    await wait('page servers', () => /Page ports \d+ \d+ \d+/u.test(echo()));
    const [nrepl, swank, slynk] = echo().match(/\d+/gu).map(Number);
    await wait('three REPLs in the same document', () => run(
      '["clojure","common-lisp","elisp"].every(key => document.body.getAttribute("data-" + key) === "42")'));
    const {connect, readForms} = require(root + '/miriclj/tests/nrepl/wire.mjs');
    const {connectEditor} = require(root + '/tests/editor-wire.mjs');
    const clj = await connect(nrepl);
    const code = await readForms('../../../mirimacs/tests/page.clj');
    const replies = await clj.request({op: 'eval', code: code.client});
    if (!replies.some(reply => reply.value === '42')) throw Error(JSON.stringify(replies));
    const calls = require('node:fs').readFileSync(root + '/mirimacs/tests/servers.lisp', 'utf8').split(/\r?\n/u);
    const peers = [];
    for (const [index, port] of [swank, slynk].entries()) {
      const peer = await connectEditor(port);
      peers.push(peer);
      peer.send(calls[index]);
      await peer.read(index ? /^\(:return \(:ok .*"42/u : /^\(:return \(:ok .*mirimacs-server-probe/iu);
    }
    page.reload();
    await wait('page runtime teardown', () => clj.closed && peers.every(peer => peer.socket.destroyed));
    await wait('fresh document', async () => visible() && !await run('document.body.hasAttribute("data-clojure")'));
    command('mirimacs-test-page-disconnected');
    await wait('REPL teardown', () => echo().includes('Page REPLs disconnected'));
    // Reuse the old page's port. This also proves its listener was released.
    ctrl('u');
    command('mirimacs-web-start-server');
    await wait('server choice', () => echo().includes('Page server'));
    text('nrepl');
    key('Enter');
    await wait('port prompt', () => echo().includes('Loopback port'));
    text(String(nrepl));
    key('Enter');
    await wait('new page listener', () => echo().includes('Page nrepl listening on 127.0.0.1:' + nrepl));
    for (const digit of String(nrepl)) key(digit, {altKey: true});
    command('mirimacs-web-start-server');
    await wait('numeric prefix server choice', () => echo().includes('Page server'));
    text('nrepl');
    key('Enter');
    await wait('existing listener', () => echo().includes('Page nrepl listening on 127.0.0.1:' + nrepl));
    const fresh = await connect(nrepl);
    if ((await fresh.request({op: 'eval', code: code.client})).some(reply => reply.value === '42'))
      throw Error('A definition survived page reload');
    command('mirimacs-web-devtools');
    await wait('guest DevTools', async () => (await tools()).some(win =>
      win.tabs.some(tab => tab.title.includes(new URL(url).host))));
    nw.Window.get().focus();
    ctrl('x');
    key('k');
    key('Enter');
    await wait('guest, listener and DevTools removal', async () => !guest() && fresh.closed && !(await tools()).length);
    require('node:fs').writeFileSync(result, 'passed');
    // Closing a clean editor should need no confirmation after browsing.
    nw.Window.get().close();
    await wait('window close', () => {
      if (/unsaved/iu.test(echo())) throw Error(echo());
      return document.body.dataset.state === 'closed';
    });
  } catch (error) {
    require('node:fs').writeFileSync(result, error.stack);
    nw.App.quit();
  }
}
