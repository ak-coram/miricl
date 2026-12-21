// node tests/editor-save.mjs [runtime directory] [library directory]
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {HostLoopback} from '../scripts/host-loopback.mjs';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {images, libraries, ports, servers} from './editor-server.mjs';
import {connectEditor} from './editor-wire.mjs';

async function exercise(image, stale) {
  const guest = await loadMiricl(image);
  const loopback = new HostLoopback(guest, servers.map(server => ports[server]));
  const clients = new Map(), ids = new Map();
  async function run(form, pattern) {
    const result = await guest.evaluateAsync(form, {eof: true});
    assert.match(result.output, pattern);
  }
  try {
    if (!stale) {
      guest.mountFile('/editor-server.lisp', await readFile('tests/fixtures/editor-server.lisp'));
      await run('(load "/editor-server.lisp")', /\bT\b/u);
    }
    for (const server of servers) {
      if (!stale) {
        const name = `miricl-${server}.wasm`;
        guest.mountFile('/' + name, await readFile(path.join(libraries, name)));
        await run(`(load "/${name}")`, /\bT\b/u);
      }
      const port = ports[server];
      await assert.rejects(connectEditor(port), {code: 'ECONNREFUSED'});
      await run(`(editor-start :${server} ${port})`, /:EDITOR-LISTENING/u);
      const peer = await connectEditor(port);
      clients.set(server, peer);
      if (stale) {
        peer.send(`(:emacs-rex (${server}:ping 999) nil ${stale.get(server)} 1)`);
        assert.match(await peer.read(/^\(:invalid-rpc /u), /^\(:invalid-rpc 1 /u);
      }
      peer.send(`(:emacs-rex (${server}:y-or-n-p-in-emacs "Proceed?") nil t 2)`);
      const [, thread] = (await peer.read(/^\(:y-or-n-p /u)).match(/^\(:y-or-n-p (\d+)/u);
      ids.set(server, thread);
      peer.send(`(:emacs-rex (${server}:ping 321) nil t 3)`);
      assert.equal(await peer.read(/^\(:return /u), '(:return (:ok 321) 3)');
    }
    assert.throws(() => guest.saveImage(), /socket|thread/iu);
    for (const [server, peer] of clients) {
      await peer.close();
      await run(`(editor-stop :${server} ${ports[server]})`, /:EDITOR-STOPPED/u);
    }
    await run('(editor-idle)', /:EDITOR-IDLE/u);
    if (!stale) return {image: guest.saveImage(), ids};
    // Keep the first save immediately after real socket shutdown. On the
    // restored guest, exercise cancellation before a worker even starts.
    for (const server of servers)
      await run(`(editor-cancel-new-worker :${server})`, /:EDITOR-CANCELLED/u);
    guest.saveImage();
  } finally {
    for (const peer of clients.values()) peer.socket.destroy();
    loopback.close();
    guest.close();
  }
}

try {
  const saved = await exercise(path.join(images, 'miricl.wasm'));
  await exercise(saved.image, saved.ids);
  console.log('Active editor save refusal, shutdown, inactive restore and restart passed.');
} catch (error) {
  // Node can fill the CI log pipe with the embedded adapter URL before
  // printing the exception. Keep the Lisp backtrace and JS locations.
  console.error((error.stack ?? String(error)).replaceAll(/data:text\/javascript,[^\s:]+/gu, 'miricl.adapter'));
  if (error.output) console.error(error.output);
  process.exitCode = 1;
}
