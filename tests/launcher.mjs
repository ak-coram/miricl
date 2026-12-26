import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {hostname} from 'node:os';
import path from 'node:path';
import {readGzipOutput, testLint, withLauncher} from './launcher-fixture.mjs';
import {testPorts} from './repl-bridge-fixture.mjs';
import {connectEditor} from './editor-wire.mjs';

await withLauncher('miricl', async (launch, cwd, help) => {
  await testLint(launch, cwd, help, import.meta.url, '.lisp', {status: 2, column: 7});
  const ports = {swank: testPorts.tcp + 5, slynk: testPorts.tcp + 6};
  assert.match(help, /--swank-port/u);
  assert.match(help, /--slynk-port/u);
  assert.match(help, /--swank\s/u);
  assert.match(help, /--slynk\s/u);
  assert.match(help, /--prepare-deps \[SYSTEM\]/u);
  assert.match(help, /--update-deps/u);
  assert.match(await launch(['--prepare-deps', 'demo', '--update-deps', 'demo'], undefined, 1), /only one/u);
  assert.match(help, /--js-entry/u);
  assert.match(await launch(['--prepare-deps'], undefined, 1), /ASDF system/u);
  assert.match(await launch(['--prepare-deps='], undefined, 1), /ASDF system/u);
  assert.match(await launch(['--prepare-deps', '--js-entry'], undefined, 1), /module specifier/u);
  assert.match(await launch(['--js-entry', 'react'], undefined, 1), /--prepare-deps/u);
  assert.match(await launch(['--prepare-deps', 'demo', '--bundle', 'demo'], undefined, 1), /without other commands/u);
  assert.match(await launch(['--swank-port=1', '--slynk-port=1'], undefined, 1), /distinct ports/u);
  assert.match(await launch(['--swank-port=0'], undefined, 1), /1 to 65535/u);
  for (const flags of [['--swank', '--swank-port=4010'], ['--slynk-port=4011', '--slynk']])
    assert.match(await launch(flags, undefined, 1), /only one/u);
  assert.match(await launch(['--swank', '--dev-server'], undefined, 1), /local terminal/u);

  assert.match(help, /--eval/u);
  assert.match(await launch(['--eval'], undefined, 1), /Missing value/u);
  assert.match(await launch(['--script'], input => input.write('(write-line "stdin")\n42\n')), /^stdin\s*$/u);
  assert.equal((await launch(['--script'], input => input.write(
    '#!/usr/bin/env miricl\n(print 42)\n(miricl:quit)\n(print :unreachable)\n'))).trim(), '42');
  const script = 'test script.lisp';
  await fs.copyFile(new URL('launcher-script.lisp', import.meta.url), path.join(cwd, script));
  await fs.copyFile(new URL('launcher-load.lisp', import.meta.url), path.join(cwd, 'load.lisp'));
  await launch(['--script', script, 'two words', '--help'], undefined, 23);
  const actions = ['--eval', '(defpackage :launcher-test (:use :cl))', '--eval', '(in-package :launcher-test)',
    '--eval', '(defparameter *answer* 41)', '--load', 'load.lisp'];
  assert.match(await launch([...actions, '--eval', '(print *answer*)', '--quit']), /^\s*42\s*$/u);
  assert.match(await launch(actions, input => input.write(
    '*answer*\n:quit\n:exit\n(unwind-protect (miricl:exit) (write-line "cleaned up")) :unreachable\n:queued\n')),
    /^\s*42\s+:QUIT\s+:EXIT\s+cleaned up\s*$/u);
  await launch(['--eval', '(handler-case (uiop:quit 256) (type-error () (miricl:exit 255)))',
    '--eval', '(error "unreachable")'], undefined, 255);
  assert.match(await launch(['--non-interactive', '--eval', '(miricl:quit) 43'], undefined, 1), /one form/u);
  assert.match(await launch(['--disable-debugger'], input => input.write(
    '(unwind-protect (miricl:quit 71) (error "batch failure"))\n(miricl:exit)\n'), 1), /batch failure/u);

  for (const file of ['launcher-program.asd', 'launcher-program.lisp'])
    await fs.copyFile(new URL(file, import.meta.url), path.join(cwd, file));
  await launch([], input => input.write('(asdf:make "launcher-program")\n(uiop:quit 17)\n'), 17);
  const program = 'launcher-program.wasm';
  const output = await launch([program], input => input.write('(print :unexpected-repl)\n'));
  assert.match(output, /Running "launcher-program.wasm" with NIL/u);
  assert.doesNotMatch(output, /UNEXPECTED-REPL/u);
  assert.match(await launch([program, '--', 'two words', '--help']), /with \("two words" "--help"\)/u);
  assert.match(await launch(['--node-arg=--no-warnings', program, '--', '--node-arg', '--version']),
    /with \("--node-arg" "--version"\)/u);
  await launch([program, '--', 'fail'], undefined, 1);
  await launch([program, '--', 'quit'], undefined, 23);
  await launch([program, '--', 'direct'], undefined, 37);
  await launch(['--directory', cwd], input => input.write('(uiop:dump-image "interactive.wasm")\n(miricl:quit)\n'));
  assert.match(await launch(['interactive.wasm'], input => input.write('(+ 13 29)\n(miricl:quit)\n')), /42/u);
  await launch(['--directory', cwd, ...actions], input => input.write('(uiop:dump-image "session.wasm.gz")\n(miricl:quit)\n'));
  await readGzipOutput(path.join(cwd, 'session.wasm.gz'));
  assert.match(await launch(['session.wasm.gz'], input => input.write('launcher-test::*answer*\n(miricl:quit)\n')), /^\s*42\s*$/u);

  for (const {servers, automatic} of [
    {servers: []}, {servers: ['swank']}, {servers: ['slynk']}, {servers: ['swank', 'slynk']},
    {servers: ['swank', 'slynk'], automatic: true},
  ]) {
    const flags = servers.flatMap(name => automatic ? ['--' + name] : ['--' + name + '-port', String(ports[name])]);
    await launch(flags, async (input, ready) => {
      // SLIME and SLY send their :init form over stdin before connecting.
      const portFile = name => `${name} port`;
      if (automatic) {
        // A cancelled pending bind must release the listener slot.
        input.write('(handler-case (miricl-net:listen-loopback 0 :timeout 0) ' +
          '(miricl-net:socket-error () :timed-out))\n');
        await ready(':TIMED-OUT');
        for (const name of servers)
          input.write(`(${name}:start-server "${portFile(name)}" :style :spawn)\n`);
      }
      input.write("(mapcar (lambda (k) (not (null (find-package k)))) '(:asdf :ql :swank :slynk))\n");
      await ready(`(T T ${servers.includes('swank') ? 'T' : 'NIL'} ${servers.includes('slynk') ? 'T' : 'NIL'})`);
      const assigned = new Set();
      for (const name of servers) {
        const port = automatic ? Number(await fs.readFile(path.join(cwd, portFile(name)), 'utf8')) : ports[name];
        assert.ok(Number.isInteger(port) && port > 0 && port <= 65535 && !assigned.has(port));
        assigned.add(port);
        const peer = await connectEditor(port);
        try {
          peer.send(`(:emacs-rex (${name}:ping 42) nil t 1)`);
          assert.equal(await peer.read(/\(:return /u), '(:return (:ok 42) 1)');
          peer.send(`(:emacs-rex (${name}:connection-info) nil t 2)`);
          const info = await peer.read(/\(:return /u);
          assert.ok(info.includes(':instance ' + JSON.stringify(hostname())), info);
        } finally {peer.socket.destroy();}
      }
      input.write('(miricl:quit 19)\n');
    }, 19);
  }

  for (const ext of ['asd', 'lisp', 'mjs'])
    await fs.copyFile(new URL('fixtures/launcher-js.' + ext, import.meta.url),
      path.join(cwd, ext === 'mjs' ? 'local module.mjs' : 'launcher-js.' + ext));
  await fs.mkdir(path.join(cwd, 'assets'));
  await fs.writeFile(path.join(cwd, 'assets/settings.bin'), Buffer.from([0, 17, 127, 128, 255]));
  const load = ['--non-interactive', '--eval', '(asdf:load-system :launcher-js)'];
  assert.match(await launch(load, undefined, 1), /local module\.mjs.*--prepare-deps/iu);
  const interactive = await launch([], input => input.write(
    '(miricl-asdf:prepare-deps :launcher-js)\n(asdf:load-system :launcher-js)\n(miricl-asdf:update-deps :launcher-js)\n(miricl:quit)\n'));
  assert.match(interactive, /Live JavaScript module loaded/u);
  assert.match(interactive, /0 dists to check/u);
  assert.match(await launch(['--update-deps', 'launcher-js']), /launcher-js-modules\.js\.gz/u);
  const prepared = await launch(['--prepare-deps', 'launcher-js', '--js-entry', './local module.mjs']);
  assert.doesNotMatch(prepared, /Live JavaScript module loaded/u);
  assert.match(await launch(load), /Live JavaScript module loaded/u);
  await assert.rejects(fs.stat(path.join(cwd, 'package.json')), {code: 'ENOENT'});
  await launch(['--prepare-deps', 'launcher-program']);
  assert.match(await launch(load), /Live JavaScript module loaded/u);
  await launch(['--non-interactive', '--eval', '(asdf:make :launcher-js)']);
  await launch(['--bundle', 'launcher-js', '--output', 'library.wasm.gz']);
  await launch(['--optimize', 'launcher-js', '--no-strip', '--native', '--output', 'packed.wasm.gz',
    '--report', 'report.wasm.gz']);
  assert.match(await fs.readFile(path.join(cwd, 'report.wasm.gz'), 'utf8'), /retained .* definition/iu);
  const isolated = path.join(cwd, 'isolated');
  await fs.mkdir(isolated);
  await fs.copyFile(path.join(cwd, 'launcher-js.wasm'), path.join(isolated, 'launcher-js.wasm'));
  assert.match(await launch(['--directory', isolated, path.join(isolated, 'launcher-js.wasm')]), /Restored JavaScript entry/u);
  for (const file of ['library.wasm', 'packed.wasm']) {
    await fs.writeFile(path.join(isolated, file), await readGzipOutput(path.join(cwd, file + '.gz')));
    assert.match(await launch(['--directory', isolated, '--non-interactive', '--load', file,
      '--eval', '(check-settings)']), /Live JavaScript module loaded/u);
  }
  await assert.rejects(fs.stat(path.join(isolated, 'assets/settings.bin')), {code: 'ENOENT'});
  await launch(['--prepare-deps', 'launcher-js']);
  await launch(['--prepare-deps', 'launcher-js/other']);
  assert.match(await launch(['--non-interactive', '--eval', '(asdf:load-system :launcher-js)',
    '--eval', '(assert (null (js:modules)))',
    '--eval', '(assert (js:module "./local module.mjs" :system :launcher-js))',
    '--eval', '(asdf:load-system "launcher-js/other")',
    '--eval', '(assert (js:module "./local module.mjs" :system (asdf:find-system "launcher-js/other")))',
    '--eval', '(assert (js:module "./local module.mjs"))']), /Live JavaScript module loaded/u);
  // A later preparation without entries clears only the selected system.
  await fs.writeFile(path.join(cwd, 'launcher-js.asd'), '(asdf:defsystem "launcher-js")');
  await launch(['--prepare-deps', 'launcher-js']);
  await fs.copyFile(new URL('fixtures/launcher-js.asd', import.meta.url), path.join(cwd, 'launcher-js.asd'));
  assert.match(await launch(load, undefined, 1), /local module\.mjs.*--prepare-deps/iu);

  // Here the definition helper itself calls JS. A failed final selection
  // must leave no bundle from a partially prepared dependency graph.
  for (const ext of ['asd', 'lisp'])
    await fs.copyFile(new URL('fixtures/launcher-using-js.' + ext, import.meta.url),
      path.join(cwd, 'launcher-using-js.' + ext));
  assert.match(await launch(['--prepare-deps', 'launcher-using-js/missing'], undefined, 1), /missing\.mjs/u);
  await assert.rejects(fs.stat(path.join(cwd, 'deps/launcher-using-js@missing-modules.js.gz')), {code: 'ENOENT'});
  const helper = await launch(['--prepare-deps', 'launcher-using-js']);
  assert.match(helper, /Live JavaScript module loaded/u);
  assert.doesNotMatch(helper, /Application selected/u);
  assert.match(await launch(['--non-interactive', '--eval', '(asdf:load-system :launcher-using-js)']),
    /Application selected by definition helper/u);

  assert.match(await launch(['--prepare-deps', '--js-entry', './local module.mjs', '--js-entry=./local module.mjs']),
    /@entries-modules\.js\.gz/u);
  assert.match(await launch(['--non-interactive', '--load', 'launcher-js.lisp']), /Live JavaScript module loaded/u);

  const project = 'another project';
  await fs.mkdir(path.join(cwd, project));
  for (const ext of ['cjs', 'lisp'])
    await fs.copyFile(new URL('fixtures/launcher-require.' + ext, import.meta.url),
      path.join(cwd, project, 'launcher-require.' + ext));
  assert.match(await launch(['--directory', project, '--script', 'launcher-require.lisp']),
    /Project directory resolved/u);
});
