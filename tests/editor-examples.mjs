// Run the documented browser examples, including automatic startup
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
async function example(file, language, marker) {
  const source = await fs.readFile(file, 'utf8');
  for (const [, type, block] of source.matchAll(/^#\+begin_src (\w+)\n([\s\S]*?)^#\+end_src/gmu))
    if (type === language && block.includes(marker)) return block;
  assert.fail(`Missing ${language} example containing ${marker} in ${file}`);
}

const offset = testPorts.tcp - 4005;
const ports = clojure ? {nrepl: 7888} : {swank: 4010, slynk: 4011};
function testPort(source, server) {
  const port = ports[server];
  assert.ok(source.includes(':port ' + port), `Expected ${server} port ${port}`);
  ports[server] += offset;
  return source.replace(':port ' + port, ':port ' + ports[server]);
}
let html;
const forms = {};
if (clojure) {
  html = testPort(await example('miriclj/README.org', 'html', 'id="nrepl"'), 'nrepl');
} else {
  const base = await example('README.org', 'html', 'loadMiricl("./miricl.wasm", {dev})');
  const startup = await example('editor.org', 'html', '/editor.lisp');
  html = base.replace(/<script type="module">[\s\S]*?<\/script>/u, startup);
  // The guide gives one load/create-server pair per editor, separated by a blank line.
  const lisp = await example('editor.org', 'lisp', '(swank:create-server');
  const pairs = lisp.trim().split(/\n\s*\n/u);
  for (const server of Object.keys(ports)) {
    const pair = pairs.find(block => block.includes(`(${server}:create-server`));
    assert.ok(pair, `Missing ${server} startup forms in editor.org`);
    forms[server] = testPort(pair, server);
  }
}
if (offset)
  html = html.replace('{dev}', '{dev: dev && {url:"ws://127.0.0.1:' + testPorts.websocket + '/repl"}}');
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
  const all = Object.keys(ports);
  for (const enabled of clojure ? [all] : [[], ['swank'], ['slynk'], all]) {
    if (!clojure) {
      const startup = enabled.map(server => forms[server]);
      await fs.writeFile(path.join(directory, 'editor.lisp'), startup.join('\n') + '\n');
    }
    const page = await browser.open(url + '?dev');
    for (let i = 0; i < (enabled === all ? 2 : 1); ++i) {
      if (i) await page.reload();
      await page.wait('document.querySelector("[data-miricl-status]")?.dataset.miriclStatus === "live"');
      if (clojure) await page.wait('document.querySelector("button")?.disabled === false');
      for (const server of Object.keys(ports)) await check(server, enabled.includes(server));
      if (clojure) await page.wait('document.querySelector("h1").textContent === "Hello, Ada!"');
    }
    await page.close();
  }
  assert.deepEqual(browser.errors, []);
  console.log(name, runtime, 'Documented development HTML, editor startup and reload passed.');
} catch (error) {
  console.error(host?.output.slice(-1024), host?.diagnostics.slice(-1024), browser?.errors);
  throw error;
} finally {
  await browser?.close();
  await host?.close();
  await fs.rm(directory, {force: true, recursive: true});
}
