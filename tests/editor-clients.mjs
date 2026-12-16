// node tests/editor-clients.mjs [images] [libraries] [node|wasmtime] [local|browser] [swank|slynk|both]
import assert from 'node:assert/strict';
import {runClient} from './editor-emacs.mjs';
import {servers, withEditorGuest} from './editor-server.mjs';

// Exercise the default contribs on release runs. A comma-separated subset
// (or the empty string for just the REPL) keeps focused iterations short.
process.env.MIRICL_EDITOR_CHECK ??= 'help,contrib,compilation,inspector,debugger,instrumentation';

await withEditorGuest(async ({submit, load, loadFixture, listen, stop, page, terminal}) => {
  for (const name of servers) {
    await load(name);
    await listen(name);
  }
  const checks = process.env.MIRICL_EDITOR_CHECK.split(',');
  if (checks.includes('inspector')) await loadFixture('objects');
  if (checks.includes('instrumentation')) await loadFixture('instrumentation');
  const controller = new AbortController();
  const clients = servers.map(server => runClient(server, controller.signal));
  try { await Promise.all(clients); }
  finally {
    controller.abort();
    await Promise.allSettled(clients);
  }
  if (checks.includes('instrumentation'))
    await submit('(editor-instrumentation:detached)', /:INSTRUMENTATION-DETACHED/u);
  const count = 41 + servers.length;
  const pattern = new RegExp(`\\b${count}\\b`);
  await submit('*app-count*', pattern);
  if (page) {
    assert.match(await terminal.send('*app-count*'), pattern);
    await page.evaluate('document.getElementById("counter").click()');
    await page.wait(`document.getElementById("value").value === "${count + 1}"`);
  }
  for (const name of servers) await stop(name);
});
