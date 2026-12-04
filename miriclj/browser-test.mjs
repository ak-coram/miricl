// Exercise the packaged UI under its Pages subpath, or pass a deployed URL.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {spawn} from 'node:child_process';
import http from 'node:http';
import path from 'node:path';
import os from 'node:os';
import {StringDecoder} from 'node:string_decoder';

const target = process.argv[2] ?? 'build/miriclj/site';
const profile = await fs.mkdtemp(path.join(os.tmpdir(), 'miriclj-chromium-'));
const prefix = '/miricl/miriclj/', failedAssets = [], exceptions = [];
let server, url = target;
if (!/^https?:\/\//u.test(target)) {
  const site = path.resolve(target);
  const manifest = JSON.parse(await fs.readFile(path.join(site, 'build.json'), 'utf8'));
  const assets = new Set([...manifest.assets, 'build.json', 'miriclj-repl.wasm']);
  server = http.createServer(async (request, response) => {
    const pathname = new URL(request.url, 'http://localhost').pathname;
    const name = pathname.slice(prefix.length) || 'index.html';
    if (!pathname.startsWith(prefix) || !assets.has(name)) {
      failedAssets.push(pathname); response.writeHead(404).end(); return;
    }
    try {
      const content = await fs.readFile(path.join(site, name));
      response.setHeader('content-type', name.endsWith('.mjs') ? 'text/javascript' :
        name.endsWith('.html') ? 'text/html' : name.endsWith('.css') ? 'text/css' : 'application/octet-stream');
      response.end(content);
    } catch (error) {failedAssets.push(error.message); response.writeHead(500).end();}
  });
  await new Promise((resolve, reject) => server.once('error', reject).listen(0, '127.0.0.1', resolve));
  url = `http://127.0.0.1:${server.address().port}${prefix}`;
}
const chromium = spawn(process.env.CHROMIUM || 'chromium', [
  '--headless', '--no-sandbox', '--disable-gpu', '--no-first-run', '--no-default-browser-check',
  '--disable-background-networking', '--no-startup-window', '--remote-debugging-pipe', '--user-data-dir=' + profile,
], {stdio: ['ignore', 'ignore', 'pipe', 'pipe', 'pipe']});
const stopped = new Promise(resolve => {chromium.once('exit', resolve); chromium.once('error', resolve);});
let diagnostics = '', received = '', nextId = 0;
const pending = new Map(), decoder = new StringDecoder();
function fail(error) {
  for (const {reject, timer} of pending.values()) {clearTimeout(timer); reject(error);}
  pending.clear();
}
chromium.stderr.on('data', data => {diagnostics = (diagnostics + data).slice(-2000);});
chromium.on('error', fail);
chromium.on('exit', code => fail(new Error(`Chromium exited (${code}): ${diagnostics}`)));
chromium.stdio[3].on('error', fail);
chromium.stdio[4].on('error', fail);
chromium.stdio[4].on('data', bytes => {
  received += decoder.write(bytes);
  let end;
  while ((end = received.indexOf('\0')) !== -1) {
    const msg = JSON.parse(received.slice(0, end)); received = received.slice(end + 1);
    if (msg.method === 'Runtime.exceptionThrown') exceptions.push(msg.params.exceptionDetails.text);
    if (msg.method === 'Network.responseReceived' && msg.params.response.status >= 400)
      failedAssets.push(msg.params.response.url);
    const request = pending.get(msg.id);
    if (!request) continue;
    pending.delete(msg.id); clearTimeout(request.timer);
    if (msg.error) request.reject(new Error(JSON.stringify(msg.error)));
    else request.resolve(msg.result);
  }
});
function send(method, params = {}, sessionId) {
  return new Promise((resolve, reject) => {
    const id = ++nextId;
    const timer = setTimeout(() => {pending.delete(id); reject(new Error(`Timed out: ${method}`));}, 15000);
    pending.set(id, {resolve, reject, timer});
    chromium.stdio[3].write(JSON.stringify({id, method, params, sessionId}) + '\0');
  });
}
try {
  const {product} = await send('Browser.getVersion');
  const {targetId} = await send('Target.createTarget', {url: 'about:blank'});
  const {sessionId} = await send('Target.attachToTarget', {targetId, flatten: true});
  const run = (method, params) => send(method, params, sessionId);
  async function js(expression) {
    const {result, exceptionDetails} = await run('Runtime.evaluate', {expression, awaitPromise: true, returnByValue: true});
    if (exceptionDetails) throw new Error(exceptionDetails.exception?.description ?? exceptionDetails.text);
    return result.value;
  }
  async function until(expression, allowStop = false) {
    const deadline = Date.now() + 180000;
    while (!await js(expression)) {
      if (failedAssets.length || exceptions.length) throw new Error([...failedAssets, ...exceptions].join('\n'));
      const failure = await js(`document.querySelector('#startup-panel[data-state=error] #startup-output')?.textContent ||
        (!${allowStop} && document.querySelector('#debugger[open] #debug-condition')?.textContent)`);
      if (failure || Date.now() > deadline) throw new Error(`${expression}\n${failure || ''}\n${await js('document.body.innerText')}`);
      await new Promise(resolve => setTimeout(resolve, 80));
    }
  }
  const byId = id => `document.getElementById(${JSON.stringify(id)})`;
  const content = id => js(byId(id) + '.textContent');
  const click = id => js(byId(id) + '.click()');
  const lastEntry = selector => js(`document.querySelector('#history li:last-child ${selector}')?.textContent`);
  const selectExample = id => js(`document.querySelector('[data-example="${id}"]').click()`);
  async function setSource(source) {
    await js(`${byId('source')}.value = ${JSON.stringify(source)}; ${byId('source')}.dispatchEvent(new Event('input'))`);
  }
  async function submit(source) {
    if (source !== undefined) await setSource(source);
    await click('evaluate'); await until('!document.querySelector("#evaluate").disabled');
    const error = await lastEntry('.error');
    if (error) throw new Error(error);
    return lastEntry('.result');
  }
  async function abortToRepl() {
    await js(`[...document.querySelectorAll('#debug-restarts button')].find(x => x.textContent.includes('Return to the Clojure REPL')).click()`);
    await until(`!${byId('debugger')}.open && !${byId('evaluate')}.disabled`, true);
    assert.equal(await lastEntry('.error'), 'Evaluation aborted.');
  }
  await run('Page.enable'); await run('Network.enable'); await run('Runtime.enable');
  const start = performance.now();
  await run('Page.navigate', {url});
  await until('document.querySelector("#evaluate")?.disabled === false');
  const startupMilliseconds = Math.round(performance.now() - start);
  assert.equal(await js("document.querySelector('header .intro').textContent"), 'Miss learning how to think today!');
  const download = await js("document.querySelector('header a[download]').href");
  assert.equal(new URL(download).pathname, new URL('miriclj-repl.wasm', url).pathname);
  assert.equal((await fetch(download, {method: 'HEAD'})).status, 200);
  console.log(`${product}, miriclj startup ${startupMilliseconds} ms`);
  const initial = await js(byId('source') + '.value');
  assert.match(initial, /\(defn tally/u);
  await selectExample('tally');
  assert.equal(await submit(), '[2 3]');
  assert.equal(await submit(initial.replace(':pear 2', ':pear 8')), '[8 9]');
  assert.equal(await submit('(tally {} :plum)'), '{:plum 1}');
  await submit('(defn call-tally [] (tally {} :plum))');
  await submit('(defn tally [m k] (assoc m k 17))');
  assert.equal(await submit('(call-tally)'), '{:plum 17}');
  assert.equal(await submit('(try (throw (ex-info "Caught" {:count 4})) (catch Exception e (get (ex-data e) :count)))'), '4');
  await selectExample('trail');
  assert.equal(await submit(), '[[0 0] [2 0] [2 1] [1 1]]');
  await selectExample('readings');
  assert.equal(await submit(), '[[4 7] 11]');
  const readings = await js(byId('source') + '.value');
  assert.equal(await submit(readings.replace(':checked? false', ':checked? true')), '[[4 90 7] 101]');
  await selectExample('seats');
  assert.equal(await submit(), '[:reserved :already-taken {:A1 "Ada"}]');
  assert.equal(await submit('(reserve-seat :A2 "Grace")'), ':reserved');
  await selectExample('alerts');
  assert.equal(await submit(), '[:check-forecast :cover-plants :log]');
  await selectExample('observe');
  assert.equal(await submit(), '[[(swap! counter inc) 7] 7]');
  assert.equal(await submit('(observe (* 6 7))'), '[(* 6 7) 42]');
  await selectExample('box');
  assert.equal(await submit(), '[:box 42 :missing 42 42 42]');
  await selectExample('debug'); await click('evaluate');
  await until(`${byId('debugger')}.open && ${byId('debug-condition')}.textContent.includes('Unknown fruit')`, true);
  assert.match(await content('debug-stack'), /inspect-fruit/iu);
  await abortToRepl();
  await submit('(def cleanup-count 0)');
  await setSource('(try (inspect-fruit :pear) (finally (def cleanup-count (inc cleanup-count))))');
  await click('evaluate');
  await until(`${byId('debugger')}.open && ${byId('debug-condition')}.textContent.includes('Unknown fruit')`, true);
  await abortToRepl();
  assert.equal(await submit('cleanup-count'), '1');
  assert.equal(await submit('(call-tally)'), '{:plum 17}');
  // Sessions saved by the first worksheet included the label in the stored text.
  const {identifier} = await run('Page.addScriptToEvaluateOnNewDocument', {source: `(() => {
    const key = 'miricl.miriclj.sessions.v1';
    const saved = JSON.parse(localStorage.getItem(key));
    const session = saved.sessions.find(item => item.id === saved.active);
    const result = session.entries.at(-1).outputs.find(output => output.className === 'result');
    result.text = '(value) ' + result.text;
    localStorage.setItem(key, JSON.stringify(saved));
  })()`});
  await run('Page.reload', {ignoreCache: true});
  await until("document.querySelector('#resume')?.disabled === false");
  await run('Page.removeScriptToEvaluateOnNewDocument', {identifier});
  assert.match(await content('history'), /call-tally/u);
  assert.equal(await lastEntry('.result'), '{:plum 17}');
  await click('resume');
  await until("document.querySelector('#evaluate')?.disabled === false");
  assert.equal(await submit('(call-tally)'), '{:plum 17}');
  await run('Emulation.setDeviceMetricsOverride', {width: 390, height: 844, mobile: true, deviceScaleFactor: 1});
  assert.equal(await submit('(.get (.-searchParams (js/URL. "https://example.test/?fruit=pear")) "fruit")'), '"pear"');
  assert.equal(await js('document.documentElement.scrollWidth <= document.documentElement.clientWidth'), true);
  assert.deepEqual(failedAssets, []); assert.deepEqual(exceptions, []);
  console.log('Native worksheet, editable examples, live Vars, debugger recovery, session replay and mobile layout passed.');
} finally {
  fail(new Error('Test finished.'));
  if (chromium.exitCode === null && chromium.signalCode === null) chromium.kill('SIGTERM');
  await stopped;
  if (server) {server.closeAllConnections(); await new Promise(resolve => server.close(resolve));}
  await fs.rm(profile, {recursive: true, force: true, maxRetries: 10, retryDelay: 100});
}
