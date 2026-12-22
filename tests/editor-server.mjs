// Test the optional libraries exactly as an application loads them. Keep
// build files, the upstream sources and Emacs's private home off the mount.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {openBrowser} from './editor-browser.mjs';
import {connectTerminal, createWebapp, startHost, testPorts, waitFor} from './repl-bridge-fixture.mjs';

export const ports = {swank: testPorts.tcp + 5, slynk: testPorts.tcp + 6};
export const [images = '.', libraries = images, runtime = 'node', mode = 'local', choice = 'both']
  = process.argv.slice(2);
export const servers = choice === 'both' ? Object.keys(ports) : [choice];
for (const name of servers) assert.ok(Object.hasOwn(ports, name));
assert.ok(['node', 'wasmtime'].includes(runtime));
assert.ok(['local', 'browser'].includes(mode));
if (runtime === 'wasmtime' && mode === 'local')
  throw Error('The WASI interpreter cannot load native editor libraries. Use node local or wasmtime browser.');

export async function withEditorGuest(test) {
  const pageMode = mode === 'browser';
  const directory = await createWebapp(path.join(images, 'miricl.wasm'));
  let host, browser, page, terminal;
  async function submit(form, expected) {
    const start = host.output.length;
    host.child.stdin.write(form + '\n');
    await waitFor(() => {
      if (host.child.exitCode !== null) throw Error(`${runtime} exited during ${form}`);
      return expected.test(host.output.slice(start));
    }, form, 30000);
    return host.output.slice(start);
  }
  async function load(name) {
    await submit(`(load "/miricl-${name}.wasm")`, /\bT\b/u);
  }
  async function loadFixture(name) {
    const file = 'editor-' + name + '.lisp';
    await fs.copyFile(path.join('tests/fixtures', file), path.join(directory, file));
    await submit(`(load "/${file}")`, /\bT\b/u);
  }
  async function listen(name, persistent = true) {
    await submit(`(editor-start :${name} ${ports[name]} ${persistent ? 't' : 'nil'})`, /:EDITOR-LISTENING/u);
  }
  async function stop(name) {
    await submit(`(editor-stop :${name} ${ports[name]})`, /:EDITOR-STOPPED/u);
  }
  async function prepare() {
    await submit('(load "/editor-server.lisp")', /\bT\b/u);
  }
  try {
    await fs.copyFile('tests/fixtures/editor-server.lisp', path.join(directory, 'editor-server.lisp'));
    for (const name of servers) {
      const file = 'miricl-' + name + '.wasm';
      await fs.copyFile(path.join(libraries, file), path.join(directory, file));
    }
    host = await startHost(runtime, path.join(images, 'miricl-repl.wasm'),
      pageMode ? 'dev-server+repl-bridge' : 'local', directory, {editor: servers.map(name => ports[name])});
    if (pageMode) {
      browser = await openBrowser();
      page = await browser.open('http://127.0.0.1:' + testPorts.http + '/?dev');
      await page.wait('globalThis.ready && app.dev.state === "connected"');
      // Capture the cause before the bridge retries or the renderer is lost.
      await page.evaluate(`app.dev.socket.addEventListener('close', ({code, reason, wasClean}) =>
        console.warn('Editor WebSocket closed', code, reason, 'clean', wasClean))`);
      terminal = await connectTerminal();
      await terminal.ready();
    }
    await prepare();
    await test({host, directory, submit, load, loadFixture, listen, stop, page, terminal, prepare});
    await submit('(editor-idle)', /:EDITOR-IDLE/u);
    if (browser) assert.deepEqual(browser.errors, []);
    host.child.stdin.write('(miricl:quit)\n');
    await host.waitForExit();
  } catch (error) {
    console.error('Host output', host?.output.slice(-2200), 'diagnostics', host?.diagnostics.slice(-1600));
    if (browser) console.error('Browser diagnostics', browser.diagnostics);
    throw error;
  } finally {
    terminal?.socket.destroy();
    await browser?.close();
    await host?.close();
    await fs.rm(directory, {recursive: true, force: true});
  }
}
