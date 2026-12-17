import assert from 'node:assert/strict';
import {withLauncher} from './launcher-fixture.mjs';
import {testPorts} from './repl-bridge-fixture.mjs';
import {connectEditor} from './editor-wire.mjs';

await withLauncher('miricl', async (launch, cwd, help) => {
  const ports = {swank: testPorts.tcp + 5, slynk: testPorts.tcp + 6};
  assert.match(help, /--swank-port/u);
  assert.match(help, /--slynk-port/u);
  assert.match(await launch(['--swank-port=1', '--slynk-port=1'], undefined, 1), /distinct ports/u);
  assert.match(await launch(['--swank-port=0'], undefined, 1), /1 to 65535/u);

  for (const servers of [[], ['swank'], ['slynk'], ['swank', 'slynk']]) {
    const flags = servers.flatMap(name => ['--' + name + '-port', String(ports[name])]);
    await launch(flags, async (input, ready) => {
      input.write("(mapcar (lambda (k) (not (null (find-package k)))) '(:asdf :ql :swank :slynk))\n");
      await ready(`(T T ${servers.includes('swank') ? 'T' : 'NIL'} ${servers.includes('slynk') ? 'T' : 'NIL'})`);
      for (const name of servers) {
        const peer = await connectEditor(ports[name]);
        try {
          peer.send(`(:emacs-rex (${name}:ping 42) nil t 1)`);
          assert.equal(await peer.read(/\(:return /u), '(:return (:ok 42) 1)');
        } finally {peer.socket.destroy();}
      }
      input.write(':quit\n');
    });
  }
});
