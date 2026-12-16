// Run the development HTML from the READMEs, including automatic startup
// after reload. Only the test port numbers differ from the examples.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import os from 'node:os';
import path from 'node:path';
import {openBrowser} from './editor-browser.mjs';
import {startHost, testPorts, waitFor} from './repl-bridge-fixture.mjs';
import {connectEditor} from './editor-wire.mjs';
import {connect as connectNrepl} from '../miriclj/tests/nrepl/wire.mjs';

const [name, images = '.', runtime = 'node', site = 'build/miriclj/site'] = process.argv.slice(2);
assert.ok(['miricl', 'miriclj'].includes(name));
const clojure = name === 'miriclj';
const source = await fs.readFile(clojure ? 'miriclj/README.org' : 'README.org', 'utf8');
const blocks = [...source.matchAll(/^#\+begin_src html\n([\s\S]*?)^#\+end_src/gmu)].map(m => m[1]);
const startup = blocks.find(block => block.includes(clojure ? 'id="nrepl"' : 'id="swank"'));
assert.ok(startup);
const base = blocks.find(block => block.includes('loadMiricl("./miricl.wasm"'));
let html = clojure ? startup : base.replace(/<script type="module">[\s\S]*?<\/script>/u, startup);
const offset = testPorts.tcp - 4005;
const ports = clojure ? {nrepl: 7888} : {swank: 4010, slynk: 4011};
if (offset) {
  html = html.replace('{dev}', '{dev: dev && {url:"ws://127.0.0.1:' + testPorts.websocket + '/repl"}}');
  for (const [server, port] of Object.entries(ports)) {
    html = html.replace(':port ' + port, ':port ' + (port + offset));
    ports[server] += offset;
  }
}
const directory = await fs.mkdtemp(path.join(os.tmpdir(), 'miricl-readme-'));
let host, browser;

async function check(server, enabled) {
  const connect = () => (clojure ? connectNrepl : connectEditor)(ports[server]);
  if (!enabled) return assert.rejects(connect(), {code: 'ECONNREFUSED'});
  let peer;
  await waitFor(async () => {
    if (browser.errors.length) throw Error(JSON.stringify(browser.errors));
    try {peer = await connect(); return true;}
    catch (error) {if (error.code !== 'ECONNREFUSED') throw error;}
  }, server + ' listener', 30000);
  try {
    if (clojure) {
      const replies = await peer.request({op: 'eval', code: '(user/greet "Ada")'});
      assert.ok(replies.some(reply => 'value' in reply), JSON.stringify(replies));
    } else {
      peer.send('(:emacs-rex (' + server + ':eval-and-grab-output "(+ 20 22)") "CL-USER" t 1)');
      assert.match(await peer.read(/^\(:return /u), /\(:ok \("" "42\b/u);
    }
  } finally {peer.socket.destroy();}
}

try {
  const image = clojure ? 'miriclj-image.wasm.gz' : 'miricl.wasm';
  const baseDir = clojure ? site : images;
  await fs.writeFile(path.join(directory, 'index.html'), html);
  await fs.copyFile(path.join(baseDir, image), path.join(directory, image));
  await fs.copyFile(path.join(clojure ? site : 'scripts', 'miricl-loader.mjs'), path.join(directory, 'miricl-loader.mjs'));
  for (const server of Object.keys(ports)) {
    const file = name + '-' + server + '.wasm';
    await fs.copyFile(path.join(images, file), path.join(directory, file));
  }
  host = await startHost(runtime, path.join(baseDir, name + '-repl.wasm'), 'dev-server+repl-bridge',
    directory, {editor: Object.values(ports)});
  browser = await openBrowser();
  const url = 'http://127.0.0.1:' + testPorts.http + '/index.html';
  const ordinary = await browser.open(url);
  await ordinary.wait('document.readyState === "complete" && performance.getEntriesByName(location.origin + "/' + image + '").length > 0');
  if (clojure) await ordinary.wait('document.querySelector("button")?.disabled === false');
  assert.equal(await ordinary.evaluate('!!document.querySelector("[data-miricl-status]")'), false);
  for (const server of Object.keys(ports)) await check(server, false);
  await ordinary.close();
  for (const query of clojure ? ['?dev'] : ['?dev', '?dev&swank', '?dev&slynk', '?dev&swank&slynk']) {
    const page = await browser.open(url + query);
    for (let i = 0; i < (clojure || query.includes('&swank&slynk') ? 2 : 1); ++i) {
      if (i) await page.reload();
      await page.wait('document.querySelector("[data-miricl-status]")?.dataset.miriclStatus === "live"');
      if (clojure) await page.wait('document.querySelector("button")?.disabled === false');
      for (const server of Object.keys(ports)) await check(server, clojure || query.includes(server));
      if (clojure) await page.wait('document.querySelector("h1").textContent === "Hello, Ada!"');
    }
    await page.close();
  }
  assert.deepEqual(browser.errors, []);
  console.log(name, runtime, 'README development HTML, editor startup and reload passed.');
} catch (error) {
  console.error(host?.output.slice(-1024), host?.diagnostics.slice(-1024), browser?.errors);
  throw error;
} finally {
  await browser?.close();
  await host?.close();
  await fs.rm(directory, {force: true, recursive: true});
}
