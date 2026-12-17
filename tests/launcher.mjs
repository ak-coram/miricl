import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {withLauncher} from './launcher-fixture.mjs';
import {testPorts} from './repl-bridge-fixture.mjs';
import {connectEditor} from './editor-wire.mjs';

await withLauncher('miricl', async (launch, cwd, help) => {
  const ports = {swank: testPorts.tcp + 5, slynk: testPorts.tcp + 6};
  assert.match(help, /--swank-port/u);
  assert.match(help, /--slynk-port/u);
  assert.match(help, /--prepare-deps \[SYSTEM\]/u);
  assert.match(help, /--js-entry/u);
  assert.match(await launch(['--prepare-deps'], undefined, 1), /ASDF system/u);
  assert.match(await launch(['--prepare-deps='], undefined, 1), /ASDF system/u);
  assert.match(await launch(['--prepare-deps', '--js-entry'], undefined, 1), /module specifier/u);
  assert.match(await launch(['--js-entry', 'react'], undefined, 1), /--prepare-deps/u);
  assert.match(await launch(['--prepare-deps', 'demo', '--bundle', 'demo'], undefined, 1), /without other commands/u);
  assert.match(await launch(['--swank-port=1', '--slynk-port=1'], undefined, 1), /distinct ports/u);
  assert.match(await launch(['--swank-port=0'], undefined, 1), /1 to 65535/u);

  assert.match(help, /--eval/u);
  assert.match(await launch(['--eval'], undefined, 1), /Missing value/u);
  assert.match(await launch(['--script'], input => input.write('(write-line "stdin")\n42\n')), /^stdin\s*$/u);
  assert.equal((await launch(['--script'], input => input.write('#!/usr/bin/env miricl\n(print 42)\n'))).trim(), '42');
  const script = 'test script.lisp';
  await fs.copyFile(new URL('launcher-script.lisp', import.meta.url), path.join(cwd, script));
  await fs.copyFile(new URL('launcher-load.lisp', import.meta.url), path.join(cwd, 'load.lisp'));
  await launch(['--script', script, 'two words', '--help'], undefined, 23);
  const actions = ['--eval', '(defpackage :launcher-test (:use :cl))', '--eval', '(in-package :launcher-test)',
    '--eval', '(defparameter *answer* 41)', '--load', 'load.lisp'];
  assert.match(await launch([...actions, '--eval', '(print *answer*)', '--quit']), /^\s*42\s*$/u);
  assert.match(await launch(actions, input => input.write('*answer*\n:quit\n')), /^\s*42\s*$/u);
  assert.match(await launch(['--non-interactive', '--eval', '42 43'], undefined, 1), /one form/u);
  assert.match(await launch(['--disable-debugger'], input => input.write('(error "batch failure")\n42\n'), 1),
    /batch failure/u);

  for (const file of ['launcher-program.asd', 'launcher-program.lisp'])
    await fs.copyFile(new URL(file, import.meta.url), path.join(cwd, file));
  await launch([], input => input.write('(asdf:make "launcher-program")\n:quit\n'));
  const program = 'launcher-program.wasm';
  const output = await launch([program], input => input.write('(print :unexpected-repl)\n'));
  assert.match(output, /Running "launcher-program.wasm" with NIL/u);
  assert.doesNotMatch(output, /UNEXPECTED-REPL/u);
  assert.match(await launch([program, '--', 'two words', '--help']), /with \("two words" "--help"\)/u);
  await launch([program, '--', 'fail'], undefined, 1);
  await launch([program, '--', 'quit'], undefined, 23);
  await launch(['--directory', cwd], input => input.write('(uiop:dump-image "interactive.wasm")\n:quit\n'));
  assert.match(await launch(['interactive.wasm'], input => input.write('(+ 13 29)\n:quit\n')), /42/u);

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

  for (const ext of ['asd', 'lisp', 'mjs'])
    await fs.copyFile(new URL('fixtures/launcher-js.' + ext, import.meta.url),
      path.join(cwd, ext === 'mjs' ? 'local module.mjs' : 'launcher-js.' + ext));
  const load = ['--non-interactive', '--eval', '(asdf:load-system :launcher-js)'];
  assert.match(await launch(load, undefined, 1), /local module\.mjs.*--prepare-deps/iu);
  const prepared = await launch(['--prepare-deps', 'launcher-js', '--js-entry', './local module.mjs']);
  assert.doesNotMatch(prepared, /Live JavaScript module loaded/u);
  assert.match(await launch(load), /Live JavaScript module loaded/u);
  await assert.rejects(fs.stat(path.join(cwd, 'package.json')), {code: 'ENOENT'});
  await launch(['--prepare-deps', 'launcher-program']);
  assert.match(await launch(load, undefined, 1), /local module\.mjs.*--prepare-deps/iu);

  // Here the definition helper itself calls JS. A failed final selection
  // must leave no bundle from a partially prepared dependency graph.
  for (const ext of ['asd', 'lisp'])
    await fs.copyFile(new URL('fixtures/launcher-using-js.' + ext, import.meta.url),
      path.join(cwd, 'launcher-using-js.' + ext));
  assert.match(await launch(['--prepare-deps', 'launcher-using-js/missing'], undefined, 1), /missing\.mjs/u);
  await assert.rejects(fs.stat(path.join(cwd, 'node_modules/.miricl/miricl.js.gz')), {code: 'ENOENT'});
  const helper = await launch(['--prepare-deps', 'launcher-using-js']);
  assert.match(helper, /Live JavaScript module loaded/u);
  assert.doesNotMatch(helper, /Application selected/u);
  assert.match(await launch(['--non-interactive', '--eval', '(asdf:load-system :launcher-using-js)']),
    /Application selected by definition helper/u);

  assert.match(await launch(['--prepare-deps', '--js-entry', './local module.mjs', '--js-entry=./local module.mjs']),
    /miricl\.js\.gz/u);
  assert.match(await launch(load), /Live JavaScript module loaded/u);

  const project = 'another project';
  await fs.mkdir(path.join(cwd, project));
  for (const ext of ['cjs', 'lisp'])
    await fs.copyFile(new URL('fixtures/launcher-require.' + ext, import.meta.url),
      path.join(cwd, project, 'launcher-require.' + ext));
  assert.match(await launch(['--directory', project, '--script', 'launcher-require.lisp']),
    /Project directory resolved/u);
});
