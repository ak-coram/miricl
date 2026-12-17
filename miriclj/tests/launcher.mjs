import assert from 'node:assert/strict';
import {withLauncher} from '../../tests/launcher-fixture.mjs';
import {testPorts} from '../../tests/repl-bridge-fixture.mjs';
import {connect} from './nrepl/wire.mjs';

const port = 7888 + testPorts.tcp - 4005;
await withLauncher('miriclj', async (launch, cwd, help) => {
  assert.match(help, /--nrepl-port/u);
  assert.doesNotMatch(help, /--swank-port|--slynk-port/u);
  const plain = await launch([], input => input.write("(resolve 'nrepl.server/start-server)\n(+ 20 22)\n"));
  assert.match(plain, /user=> nil\s+user=> 42/u);
  await launch(['--nrepl-port', String(port)], async (input, ready) => {
    input.write('(def initial 40)\n');
    await ready("#'user/initial");
    const client = await connect(port);
    try {
      const result = await client.request({op: 'eval', code: '(+ user/initial 2)'});
      assert.ok(result.some(message => message.value === '42'), JSON.stringify(result));
    } finally {client.close();}
    input.write('(nrepl.server/stop-server editor)\n');
  });
});
