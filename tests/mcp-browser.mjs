// CHROMIUM=chromium node tests/mcp-browser.mjs [--launchers] [gocl] [goclj]
// Use the existing development pages and their locally built images.
import assert from 'node:assert/strict';
import {randomUUID} from 'node:crypto';
import fs from 'node:fs/promises';
import path from 'node:path';
import {openBrowser} from './editor-browser.mjs';
import {complete, connect} from './mcp-client.mjs';
import {testPorts, waitFor} from './repl-bridge-fixture.mjs';

async function exercise(browser, call, directory) {
  const clj = directory === 'goclj';
  const fixture = stem => 'tests/fixtures/mcp/' + stem + (clj ? '.clj' : '.lisp');
  const name = packaged ? directory : 'mcp-browser-' + randomUUID();
  const queue = path.join(packaged ? directory : '.', 'build', 'kernel-repl', name);
  const target = {name};

  async function status() {
    const data = await call('repl_sessions', {name});
    const session = data.sessions?.find(s => s.name === name);
    assert.equal(session?.instance, target.instance, data.error);
    return session.browser;
  }

  async function connected(page, oldId) {
    await page.wait('!!globalThis.miriclInterpreter', 120000);
    let info;
    await waitFor(async () => {
      info = await status();
      return info.state === 'connected' && info.id !== oldId;
    }, directory + ' browser connection');
    assert.match(info.id, /\S/);
    assert.equal(info.language, clj ? 'clojure' : 'common-lisp');
    assert.match(info.imageId, /^[a-f0-9]{64}$/);
    if (clj) assert.equal(info.clojureVersion, '0.0.0' + (info.version ? '-' + info.version : ''));
    return info.id;
  }

  async function evaluate(browserId, stem) {
    const input = packaged ? {code: await fs.readFile(fixture(stem), 'utf8')} : {file: fixture(stem)};
    const receipt = await call('repl_eval', {...target, browserId, ...input, waitMs: 0});
    assert.match(receipt.id, /\S/, receipt.error);
    assert.equal(receipt.instance, target.instance);
    return complete(call, receipt);
  }

  const attribute = 'document.getElementById("app").getAttribute("data-mcp-result")';
  async function checkDOM(page, browserId) {
    // A different marker on every call detects stale responses after errors and reloads.
    const marker = 'λ-' + randomUUID();
    await page.evaluate('document.title = ' + JSON.stringify(marker));
    const answer = await evaluate(browserId, 'browser');
    assert(!answer.error, answer.error);
    assert(answer.output.includes(marker), JSON.stringify(answer));
    if (clj) assert.equal(answer.value, '42');
    else assert.match(answer.output, /\b42\b/);
    // The development indicator may prefix the title with a connection dot.
    const title = await page.evaluate('document.title');
    assert(title.includes(marker));
    assert.equal(await page.evaluate(attribute), title);
  }

  const receipt = packaged ? (await call('repl_sessions', {name})).sessions[0] : await call('dev_start', {name, directory,
    httpPort: testPorts.http, websocketPort: testPorts.websocket});
  target.instance = receipt.instance;
  try {
    const ready = await complete(call, receipt);
    assert(ready.url && target.instance, ready.error);
    const waiting = await status();
    assert.equal(waiting.state, 'waiting');
    assert.equal(waiting.id, undefined);
    const request = {...target, file: fixture('browser'), waitMs: 0};
    assert.match((await call('repl_eval', request)).error, /browser|page|connect/i);

    const page = await browser.open(ready.url);
    try {
      const first = await connected(page);
      await checkDOM(page, first);
      assert.match((await evaluate(first, 'error')).error, /mcp-unknown/i);
      await checkDOM(page, first);

      await page.reload();
      const next = await connected(page, first);
      const stale = await complete(call, await call('repl_eval', {...request, browserId: first}));
      assert.match(stale.error, /browser|page|connect/i);
      assert.equal(await page.evaluate(attribute), null);
      await checkDOM(page, next);
      const reload = await complete(call, await call('dev_reload', {...target, browserId: next, waitMs: 0}));
      assert(reload.reloaded, reload.error);
      assert.equal(reload.previousBrowserId, next);
      assert.equal(reload.browserId, await connected(page, next));
      assert.equal(await page.evaluate(attribute), null);
      await checkDOM(page, reload.browserId);
    } finally {await page.close();}
  } finally {
    if (target.instance) {
      const stopped = await call('repl_stop', target);
      assert(stopped.stopped, stopped.error);
      await fs.rm(packaged ? path.join(queue, target.instance) : queue, {recursive: true, force: true});
    }
  }
}

const apps = process.argv.slice(2);
const packaged = apps[0] === '--launchers';
if (packaged) apps.shift();
if (!apps.length) apps.push('gocl');
for (const app of apps) assert(['gocl', 'goclj'].includes(app), 'Expected gocl or goclj');
const browser = await openBrowser();
try {
  for (const app of apps) {
    const client = packaged ? await connect('sh', ['build/launchers/' + (app === 'gocl' ? 'miricl' : 'miriclj'),
      '--dev-server', '--mcp', '--directory', app, '--http-port', String(testPorts.http),
      '--websocket-port', String(testPorts.websocket)]) : await connect();
    try {
      await exercise(browser, client.call, app);
      assert.deepEqual(browser.errors, []);
      console.log(app, 'MCP browser evaluation, recovery and reload passed.');
    } finally {await client.close();}
  }
} finally {await browser.close();}
