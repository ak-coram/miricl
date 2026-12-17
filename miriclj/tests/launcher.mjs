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
  for (const flag of ['--eval', '--init', '--main', '--repl']) assert.ok(help.includes(flag));
  const copy = (source, target) => fs.copyFile(new URL(source, import.meta.url), path.join(cwd, target));
  await copy('launcher-init.clj', 'init file.clj');
  await copy('launcher-script.clj', 'say.clj');
  await fs.mkdir(path.join(cwd, 'launcher'));
  await copy('launcher-main.clj', 'launcher/say_hello.clj');
  const init = ['-e', '(def seed 40) nil false', '--init', 'init file.clj'];
  const outputLines = text => text.trim().split(/\r?\n/u);
  assert.deepEqual(outputLines(await launch([...init, '--eval', 'launcher.init/answer *command-line-args*'])),
    ["#'user/seed", 'false', '42']);
  assert.deepEqual(outputLines(await launch(['-e', '(def seed 40)', '-i', 'init file.clj',
    '-e', '(vec launcher.init/args)', '-m', 'launcher.say-hello', 'two words', '--help'])),
    ["#'user/seed", '["two words" "--help"]', '["two words" "--help"] true']);
  assert.equal((await launch(['--main', 'launcher.say-hello', 'hi'])).trim(), '["hi"] true');
  assert.equal((await launch(['say.clj', 'hello', '-r'])).trim(), '"say.clj" ["hello" "-r"]');
  assert.equal((await launch(['-', '42'], input => input.write('(println (first *command-line-args*))\n:unprinted\n'))).trim(), '42');
  assert.match(await launch([...init, '-r', 'arg'], input => input.write('[launcher.init/answer (first *command-line-args*)]\n')),
    /user=> \[42 "arg"\]/u);
  assert.match(await launch(['--repl'], input => input.write('(+ 1 2)\n')), /user=> 3/u);
  assert.match(await launch(['-m', 'not.available'], undefined, 1), /not\.available/u);
  assert.match(await launch(['--eval', '(no-such-call)'], undefined, 1), /no-such-call/u);
  assert.match(await launch(['-i'], undefined, 1), /Missing value/u);
  const files = ['library-defs.clj', 'library-calls.clj', 'launcher-module.clj'];
  for (const file of files) await fs.copyFile(new URL(file, import.meta.url), path.join(cwd, file));
  await copy('launcher-module.mjs', 'local module.mjs');
  assert.match(await launch(['-i', 'launcher-module.clj'], undefined, 1), /local module\.mjs.*--prepare-deps/iu);
  await launch(['--prepare-deps']);
  const check = await fs.readFile(new URL('launcher-bundle-check.clj', import.meta.url), 'utf8');
  assert.match(await launch(['--bundle', ...files], undefined, 1), /--output/u);
  assert.match(await launch(['--bundle', ...files, '--direct-linking=bad'], undefined, 1), /--direct-linking/u);
  const output = 'dist/shop library.wasm';
  for (const [flags, expected] of [[[], 'second'], [['--native', '--direct-linking=all'], 'first']]) {
    await launch(['--bundle', ...files, '--output', output, ...flags]);
    const result = await launch([], input => input.write(check));
    assert.ok(result.includes(`[:${expected} 42]`), result);
    assert.ok(result.includes('[[40 42 43 44] [5 10 15 20]]'), result);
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
