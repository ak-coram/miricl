import assert from 'node:assert/strict';
import {createHash, randomUUID} from 'node:crypto';
import {readFile, rm} from 'node:fs/promises';
import path from 'node:path';
import {complete, connect} from '../../tests/mcp-client.mjs';
import {testPorts, waitFor} from '../../tests/repl-bridge-fixture.mjs';

export async function testBrowserMcp(site, page) {
  const cwd = path.dirname(site), name = 'mirimacs-' + randomUUID();
  const client = await connect(process.execPath, [path.join(site, 'node.mjs'), '--mcp'], {cwd});
  const {call} = client;
  const target = {name};
  try {
    const receipt = await call('dev_start', {name, directory: path.basename(site),
      httpPort: testPorts.http, websocketPort: testPorts.websocket});
    target.instance = receipt.instance;
    const ready = await complete(call, receipt);
    assert.ok(ready.url && target.instance, ready.error);
    await page.command('Page.navigate', {url: ready.url});
    await page.wait('location.search.includes("dev=1") && document.body?.dataset.state === "ready"', 120000);
    let browser;
    await waitFor(async () => {
      const {sessions} = await call('repl_sessions', {name});
      browser = sessions.find(s => s.instance === target.instance)?.browser;
      return browser?.state === 'connected';
    }, 'mirimacs Worker connection');
    assert.equal(browser.language, 'elisp');
    const image = await readFile(path.join(site, 'mirimacs-browser.wasm'));
    assert.equal(browser.imageId, createHash('sha256').update(image).digest('hex'));
    const evaluate = async (fixture, browserId = browser.id) => {
      const code = await readFile(new URL(fixture, import.meta.url), 'utf8');
      return complete(call, await call('repl_eval', {...target, browserId, code}));
    };
    await page.command('Input.insertText', {text: 'typed'});
    assert.match((await evaluate('../../tests/fixtures/mcp/error.el')).error, /mcp-unknown/i);
    const result = await evaluate('mcp-browser.el');
    assert.equal(result.value, '"typed"', JSON.stringify(result));
    await page.wait('paint.rows[0]?.text === "typed via MCP"');
    const reload = await complete(call, await call('dev_reload', {...target, browserId: browser.id}));
    assert.ok(reload.reloaded, reload.error);
    assert.notEqual(reload.browserId, browser.id);
    assert.equal((await evaluate('mcp-browser.el', reload.browserId)).value, '""');
    await page.wait('paint.rows[0]?.text === " via MCP"');
  } finally {
    try {
      if (target.instance) {
        const stopped = await call('repl_stop', target);
        assert.ok(stopped.stopped, stopped.error);
        await rm(path.join(cwd, 'build', 'kernel-repl', name), {recursive: true, force: true});
      }
    } finally {await client.close();}
  }
}
