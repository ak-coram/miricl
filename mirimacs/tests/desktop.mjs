// The ordinary adapter test needs no display. The desktop CI job also
// exercises the packaged launcher and its pinned NW.js in a fresh profile.
import assert from 'node:assert/strict';
import {spawn} from 'node:child_process';
import {once} from 'node:events';
import {appendFile, cp, mkdtemp, readFile, rm, writeFile} from 'node:fs/promises';
import {createServer} from 'node:http';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {launcherTimeouts} from '../../tests/launcher-fixture.mjs';

const site = path.resolve(process.argv[2] ?? 'build/mirimacs');
const cwd = process.cwd();
const directory = await mkdtemp(path.join(tmpdir(), 'mirimacs display '));
try {
  if (process.argv[3] === 'nw') await testWindow();
  else await testAdapter();
} finally {
  process.chdir(cwd);
  await rm(directory, {recursive: true, force: true});
}

async function testAdapter() {
  const {desktop} = await import(pathToFileURL(path.join(site, 'desktop.mjs')));
  const file = path.join(directory, 'notes.txt');
  await writeFile(file, 'original');
  const attach = desktop({args: ['--chdir', directory, 'notes.txt'], program: path.join(site, 'node.mjs')});
  let frame, error;
  const send = attach({receive(data) {
    if (data.error) error = data.error;
    if (data.frame) frame = data.frame;
  }});
  async function input(kind, value = '') {
    await send({kind, value, columns: 84, rows: 24});
    assert.ifError(error);
  }
  await input('start');
  assert.match(frame.mode, /notes\.txt/u);
  assert.equal(frame.lines[0], 'original');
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
  await input('key', 'C-x');
  await input('key', 'b');
  await input('text', 'notes.txt');
  await input('key', 'RET');
  await input('key', 'x');
  assert.equal(frame.lines[0], 'xoriginal');
  await input('close');
  assert.match(frame.echo, /unsaved/iu);
  await input('text', 'yes');
  await input('key', 'RET');
  assert.equal(frame.quit, true);
  assert.equal(await readFile(file, 'utf8'), 'original');
  console.log('Desktop file visit, scratch, input and close confirmation passed.');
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
      JSON.stringify([url, result, launcherTimeouts.ready]) + ');');
    await appendFile(path.join(app, 'nw/index.html'), '<script src="./check.js"></script>');
    // Keep an initial runtime download outside the GUI watchdog.
    const {desktopRuntime, desktopPaths} = await import(pathToFileURL(path.join(app, 'desktop-launch.mjs')));
    await desktopRuntime(desktopPaths().cache);
    const child = spawn(process.execPath, [path.join(app, 'node.mjs'),
      '--profile-directory', path.join(directory, 'profile'), '-Q'],
      {cwd: directory, stdio: 'inherit', timeout: launcherTimeouts.exit, killSignal: 'SIGKILL'});
    const [code, signal] = await once(child, 'exit');
    assert.equal(code, 0, 'NW.js exited with ' + (signal ?? code));
    const status = await readFile(result, 'utf8');
    assert.equal(status, 'passed', status);
    console.log('NW.js live page, links, history, form, Isearch, guest DevTools and teardown passed.');
  } finally {
    server.close();
    server.closeAllConnections();
  }
}

async function exerciseWindow(url, result, timeout) {
  const input = document.getElementById('input');
  const mode = () => document.getElementById('mode').textContent;
  const echo = () => document.getElementById('echo').textContent;
  const tools = () => new Promise(resolve =>
    chrome.windows.getAll({populate: true, windowTypes: ['devtools']}, resolve));
  async function wait(label, ready) {
    const end = Date.now() + timeout;
    while (!await ready()) {
      if (Date.now() > end || document.body.dataset.state === 'failed')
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
    command('mirimacs-web-devtools');
    await wait('guest DevTools', async () => (await tools()).some(win =>
      win.tabs.some(tab => tab.title.includes(new URL(url).host))));
    nw.Window.get().focus();
    ctrl('x');
    key('k');
    key('Enter');
    await wait('guest and DevTools removal', async () => !guest() && !(await tools()).length);
    require('node:fs').writeFileSync(result, 'passed');
  } catch (error) {
    require('node:fs').writeFileSync(result, error.stack);
  } finally {
    nw.App.quit();
  }
}
