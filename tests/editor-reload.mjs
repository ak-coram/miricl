// Lose the entire page with outstanding requests, keeping the bridge
// and the plain TCP terminal. Every new page starts from the same image.
import assert from 'node:assert/strict';
import {ports, runtime, servers, withEditorGuest} from './editor-server.mjs';
import {connectEditor, packet} from './editor-wire.mjs';

await withEditorGuest(async ({load, listen, prepare, page, terminal, submit}) => {
  assert.ok(page, 'Select browser mode');
  const peers = [];
  async function connect(server) {
    const client = await connectEditor(ports[server]);
    peers.push(client);
    return client;
  }
  async function reload() {
    await page.reload();
    await Promise.all(peers.splice(0).map(peer => peer.ended()));
    await page.wait('globalThis.ready && app.dev.state === "connected"');
    await terminal.ready();
    for (const server of servers)
      await assert.rejects(connect(server), {code: 'ECONNREFUSED'});
    assert.match(await terminal.send('*app-count*'), /\b41\b/u);
    await prepare();
  }
  try {
    for (const server of servers) {
      await load(server);
      await listen(server);
      const input = await connect(server);
      input.send(`(:emacs-rex (${server}:y-or-n-p-in-emacs "Continue?") "CL-USER" t 1)`);
      await input.read(/^\(:y-or-n-p /u);
      const stopped = await connect(server);
      stopped.send(`(:emacs-rex (cl-user::editor-stop-in-debugger :${server}) "CL-USER" t 2)`);
      await stopped.read(/^\(:debug-activate /u);
      const busy = await connect(server);
      busy.send(`(:emacs-rex (${server}:eval-and-grab-output "(progn (incf *app-count*) (loop))") "CL-USER" t 3)`);
      await submit('(loop until (> *app-count* 41) do (sleep 0.01) finally (return *app-count*))', /\b42\b/u);
      const partial = await connect(server);
      partial.socket.write(packet(`(:emacs-rex (${server}:ping 999) nil t 4)`).subarray(0, 9));
      await reload();
      await load(server);
      await listen(server);
      const fresh = await connect(server);
      fresh.send(`(:emacs-rex (${server}:eval-and-grab-output "(incf *app-count*)") "CL-USER" t 1)`);
      assert.match(await fresh.read(/^\(:return /u), /\(:ok \("" "42\b/u);
      assert.match(await terminal.send('*app-count*'), /\b42\b/u);
      assert.match(await terminal.send('*editor-cleaned*'), /\bNIL\b/u);
      await reload();
    }
    console.log(runtime, 'page reload retired the stopped, busy, pending and idle editor connections.');
  } finally {for (const peer of peers) peer.socket.destroy();}
});
