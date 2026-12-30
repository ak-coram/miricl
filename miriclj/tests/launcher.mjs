import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {readGzipOutput, testLint, withLauncher} from '../../tests/launcher-fixture.mjs';
import {testPorts} from '../../tests/repl-bridge-fixture.mjs';
import {testLauncherGit} from './launcher-git.mjs';
import {connect, readForms} from './nrepl/wire.mjs';

const port = 7888 + testPorts.tcp - 4005;
const quit = await readForms('../quit.clj');
await withLauncher('miriclj', async (launch, cwd, help) => {
  await testLint(launch, cwd, help, import.meta.url, '.clj', {status: 3, column: 6});
  await testLauncherGit(launch);
  assert.match(help, /--nrepl-port/u);
  assert.match(help, /--nrepl\s/u);
  assert.doesNotMatch(help, /--swank-port|--slynk-port/u);
  assert.match(await launch(['--nrepl-port=0'], undefined, 1), /1 to 65535/u);
  assert.match(await launch(['--nrepl', '--nrepl-port=7888'], undefined, 1), /only one/u);
  assert.match(await launch(['--nrepl', '--dev-server'], undefined, 1), /local terminal/u);
  const plain = await launch([], input => input.write(
    "(resolve 'nrepl.server/start-server)\n(resolve 'editor)\n(+ 20 22)\n" + quit.keyword + '\n' + quit.finish + '\n'));
  assert.match(plain, /user=> #'nrepl\.server\/start-server\s+user=> nil\s+user=> 42/u);
  assert.match(plain, /user=> :exit\s+user=> :quit\s+user=> :cleanup\s*$/u);
  await launch(['-e', quit.status, '-r'], undefined, 23);
  await launch(['-e', quit.main, '-m', 'user'], undefined, 17);
  assert.equal((await launch(['-'], input => input.write(quit.finish))).trim(), ':cleanup');
  for (const flag of ['--eval', '--init', '--main', '--repl']) assert.ok(help.includes(flag));
  const copy = (source, target) => fs.copyFile(new URL(source, import.meta.url), path.join(cwd, target));
  await copy('launcher-init.clj', 'init file.clj');
  await copy('launcher-script.clj', 'say.clj');
  await fs.mkdir(path.join(cwd, 'launcher'));
  await copy('launcher-main.clj', 'launcher/say_hello.clj');
  await copy('launcher-target.cljc', 'launcher/target.cljc');
  const backends = ['web', 'node', 'wasi'];
  for (const backend of backends) await copy('launcher-' + backend + '.clj', 'launcher/' + backend + '.clj');
  assert.match(help, /--target/u);
  assert.match(await launch(['--target', 'unknown', '-e', '42'], undefined, 1), /--target/u);
  const selected = name => {
    const hosts = ['browser', 'node', 'wasi'];
    const allowed = name === 'all' ? hosts : name.split(',');
    const loaded = hosts.map(host => allowed.includes(host)).join(' ');
    const chosen = allowed.length > 1 ? 'node' : name;
    return `[[:${chosen} :test] :${chosen} [${loaded}] :node]`;
  };
  for (const name of [undefined, 'portable', 'node', 'browser', 'wasi', 'all', 'browser,node']) {
    const flags = name ? ['--target', name] : [];
    const result = await launch([...flags, '-e', "(require 'launcher.target)", '-e', '(launcher.target/selected)']);
    assert.equal(result.trim(), selected(name ?? 'portable'));
  }
  assert.match(await launch(['--target=all', '-e', '(miriclj/target-case :wasi 1)'], undefined, 1),
    /No matching clause.*node/u);
  // Both library formats carry the selected namespaces. Load with no
  // corresponding sources and under a different build target.
  const libraries = [['browser', []], ['browser,node', ['--native', '--direct-linking=all']]];
  for (const [name, flags] of libraries)
    await launch(['--target=' + name, '--bundle', 'launcher/target.cljc', '--output', name + '.wasm', ...flags]);
  for (const backend of backends) await fs.unlink(path.join(cwd, 'launcher', backend + '.clj'));
  for (const [name] of libraries) {
    const result = await launch(['--target=wasi', '-e', `(miriclj/load-library "${name}.wasm")`,
      '-e', '(launcher.target/selected)']);
    assert.equal(result.trim().split(/\r?\n/u).at(-1), selected(name));
  }
  const init = ['-e', '(def seed 40) nil false', '--init', 'init file.clj'];
  const outputLines = text => text.trim().split(/\r?\n/u);
  assert.deepEqual(outputLines(await launch([...init, '--eval', 'launcher.init/answer *command-line-args*'])),
    ["#'user/seed", 'false', '42']);
  assert.deepEqual(outputLines(await launch(['-e', '(def seed 40)', '-i', 'init file.clj',
    '-e', '(vec launcher.init/args)', '-m', 'launcher.say-hello', 'two words', '--help'])),
    ["#'user/seed", '["two words" "--help"]', '["two words" "--help"] true']);
  assert.equal((await launch(['--main', 'launcher.say-hello', 'hi'])).trim(), '["hi"] true');
  assert.equal((await launch(['say.clj', 'hello', '-r'])).trim(), '"say.clj" ["hello" "-r"]');
  assert.equal((await launch(['--node-arg=--no-warnings', 'say.clj', '--node-arg', '--version'])).trim(),
    '"say.clj" ["--node-arg" "--version"]');
  assert.equal((await launch(['-', '42'], input => input.write('(println (first *command-line-args*))\n:unprinted\n'))).trim(), '42');
  assert.match(await launch([...init, '-r', 'arg'], input => input.write('[launcher.init/answer (first *command-line-args*)]\n')),
    /user=> \[42 "arg"\]/u);
  assert.match(await launch(['--repl'], input => input.write('(+ 1 2)\n')), /user=> 3/u);
  assert.match(await launch(['-m', 'not.available'], undefined, 1), /not\.available/u);
  assert.match(await launch(['--eval', '(no-such-call)'], undefined, 1), /no-such-call/u);
  assert.match(await launch(['-i'], undefined, 1), /Missing value/u);
  const savedSession = await launch([...init, '-r', 'original'], input => input.write(
    '(miriclj/save-image nil)\n(miriclj/save-image "session.wasm.gz")\n(first *command-line-args*)\n'));
  assert.match(savedSession, /nonempty guest filename/u);
  assert.match(savedSession, /user=> true\s+user=> "original"/u);
  await readGzipOutput(path.join(cwd, 'session.wasm.gz'));
  assert.match(await launch(['session.wasm.gz'], input =>
    input.write('[launcher.init/answer (first launcher.init/args) *command-line-args*]\n')),
    /user=> \[42 "original" nil\]/u);
  assert.match(await launch(['session.wasm.gz', '-r', 'next'], input => input.write('(first *command-line-args*)\n')),
    /user=> "next"/u);
  await copy('launcher-ports.cljc', 'launcher/ports.cljc');
  const discovery = '(.join (miriclj.internal/javascript-modules (slurp "launcher/ports.cljc") "launcher/ports.cljc") ",")';
  assert.equal((await launch(['--target=all', '-e', discovery])).trim(), '"./browser module.mjs,./node module.mjs"');
  // Only the active target's file exists during discovery. Check each graph
  // after preparing the others and removing all the original JS modules.
  for (const name of ['browser', 'node']) {
    const file = name + ' module.mjs';
    await copy('launcher-module.mjs', file);
    await launch(['--target', name, '--prepare-deps']);
    await fs.unlink(path.join(cwd, file));
  }
  const files = ['library-defs.clj', 'library-calls.clj', 'launcher-module.clj'];
  for (const file of files) await copy(file, file);
  await copy('launcher-module.mjs', 'local module.mjs');
  assert.match(await launch(['-i', 'launcher-module.clj'], undefined, 1), /local module\.mjs.*--prepare-deps/iu);
  await launch(['--prepare-deps']);
  await fs.unlink(path.join(cwd, 'local module.mjs'));
  for (const [name, expected] of [['browser', '42'], ['node', '43']]) {
    const result = await launch(['--target', name, '-i', 'launcher/ports.cljc', '-e', '(launcher.ports/values-now)']);
    assert.equal(result.trim(), expected);
  }
  await launch(['--target=browser', '--bundle', 'launcher/ports.cljc', '--output', 'browser-ports.wasm']);
  const ports = await launch(['-e', '(miriclj/load-library "browser-ports.wasm")', '-e', '(launcher.ports/values-now)']);
  assert.equal(ports.trim().split(/\r?\n/u).at(-1), '42');
  const check = await fs.readFile(new URL('launcher-bundle-check.clj', import.meta.url), 'utf8');
  assert.match(await launch(['--bundle', ...files], undefined, 1), /--output/u);
  assert.match(await launch(['--bundle', ...files, '--direct-linking=bad'], undefined, 1), /--direct-linking/u);
  const output = 'dist/shop library.wasm';
  for (const [flags, expected, target] of [
    [[], 'second', output], [['--native', '--direct-linking=all'], 'first', output + '.gz']
  ]) {
    await launch(['--bundle', ...files, '--output', target, ...flags]);
    if (target !== output)
      await fs.writeFile(path.join(cwd, output), await readGzipOutput(path.join(cwd, target)));
    const result = await launch([], input => input.write(check));
    assert.ok(result.includes(`[:${expected} 42]`), result);
    assert.ok(result.includes('[[40 42 43 44] [5 10 15 20]]'), result);
  }
  const saved = await fs.readFile(path.join(cwd, output));
  assert.match(await launch(['--bundle', 'absent.clj', '--output', output], undefined, 1), /absent\.clj/u);
  assert.deepEqual(await fs.readFile(path.join(cwd, output)), saved);
  async function checkServer(flags, checkPort, exitSession = false) {
    await launch(flags, async (input, ready) => {
      input.write('(def initial 40)\n');
      const listening = /nrepl listening on 127\.0\.0\.1:(\d+)\s/u;
      const errors = await ready("#'user/initial", listening);
      const bound = Number(listening.exec(errors)[1]);
      assert.ok(bound > 0 && bound <= 65535);
      const client = await connect(bound);
      try {
        const result = await client.request({op: 'eval', code: '[(+ user/initial 2) (:port user/editor)]'});
        assert.ok(result.some(message => message.value === `[42 ${bound}]`), JSON.stringify(result));
      } finally {client.close();}
      await checkPort(bound);
      input.write(exitSession ? quit.status + '\n' : '(nrepl.server/stop-server editor)\n');
    }, exitSession ? 23 : 0);
  }
  await checkServer(['--nrepl-port', String(port)], bound => assert.equal(bound, port), true);
  await checkServer(['--nrepl'], first =>
    checkServer(['--nrepl'], second => assert.notEqual(first, second)));
});
