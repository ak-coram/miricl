import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {withLauncher} from '../../tests/launcher-fixture.mjs';
import {testPorts} from '../../tests/repl-bridge-fixture.mjs';
import {connect} from './nrepl/wire.mjs';

const port = 7888 + testPorts.tcp - 4005;
await withLauncher('miriclj', async (launch, cwd, help) => {
  assert.match(help, /--nrepl-port/u);
  assert.doesNotMatch(help, /--swank-port|--slynk-port/u);
  const plain = await launch([], input => input.write("(resolve 'nrepl.server/start-server)\n(resolve 'editor)\n(+ 20 22)\n"));
  assert.match(plain, /user=> #'nrepl\.server\/start-server\s+user=> nil\s+user=> 42/u);
  const files = ['library-defs.clj', 'library-calls.clj'];
  for (const file of files) await fs.copyFile(new URL(file, import.meta.url), path.join(cwd, file));
  assert.match(await launch(['--bundle', ...files], undefined, 1), /--output/u);
  assert.match(await launch(['--bundle', ...files, '--direct-linking=bad'], undefined, 1), /--direct-linking/u);
  const output = 'dist/shop library.wasm';
  for (const [flags, expected] of [[[], 'second'], [['--native', '--direct-linking=all'], 'first']]) {
    await launch(['--bundle', ...files, '--output', output, ...flags]);
    const result = await launch([], input => input.write(
      `(miriclj/load-library "${output}")\n(batch.calls/earlier 42)\n`));
    assert.ok(result.includes(`[:${expected} 42]`), result);
  }
  const saved = await fs.readFile(path.join(cwd, output));
  assert.match(await launch(['--bundle', 'absent.clj', '--output', output], undefined, 1), /absent\.clj/u);
  assert.deepEqual(await fs.readFile(path.join(cwd, output)), saved);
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
