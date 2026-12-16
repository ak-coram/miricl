// Repeated reload and automatic reconnection use the unmodified clients.
import assert from 'node:assert/strict';
import {runClient} from './editor-emacs.mjs';
import {servers, withEditorGuest} from './editor-server.mjs';
import {waitFor} from './repl-bridge-fixture.mjs';

await withEditorGuest(async ({load, listen, stop, page, terminal, prepare, submit}) => {
  assert.ok(page, 'Select browser mode');
  async function start(authenticate = false) {
    for (const name of servers) {
      await load(name);
      if (authenticate) await submit(`(editor-authentication :${name} t)`, /:EDITOR-CONFIGURED/u);
      await listen(name);
    }
  }
  await start();
  const controller = new AbortController();
  const logs = servers.map(() => '');
  const clients = servers.map((name, i) => runClient(name, controller.signal,
    'tests/editor-reconnect.el', output => {logs[i] = output;}));
  const finished = Promise.all(clients);
  try {
    const auth = 'miricl authentication check ready';
    for (const line of ['miricl handshake 1 ready', 'miricl handshake 2 ready', auth]) {
      await Promise.race([finished, waitFor(() => logs.every(log => log.includes(line)), line, 45000)]);
      assert.match(await terminal.send('(incf *app-count*)'), /\b42\b/u);
      await page.reload();
      await page.wait('globalThis.ready && app.dev.state === "connected"');
      await prepare();
      await start(line === auth);
    }
    await finished;
    assert.match(await terminal.send('*app-count*'), /\b41\b/u);
  } finally {
    controller.abort();
    await Promise.allSettled(clients);
  }
  for (const name of servers) await stop(name);
});
