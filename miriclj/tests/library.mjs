import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {openNodeSession} from '../node.mjs';

const site = process.env.MIRICLJ_TEST_SITE;
const fixture = file => fs.readFile(new URL(file, import.meta.url), 'utf8');
const check = await fixture('library-check.clj');
const modes = [
  [':direct-linking t', '[[:first 1] [:second 2] [:live 3] :replacement 5 [:second 5] [:live 6] [:first 7] [:first 8]]'],
  ['', '[[:live 1] [:live 2] [:live 3] :replacement :live [:second 5] [:live 6] [:live-copy 7] [:first 8]]'],
  [':direct-linking nil', '[[:live 1] [:live 2] [:live 3] :replacement :live [:second 5] [:live 6] [:live-copy 7] [:live 8]]'],
];

const compiler = await openNodeSession({site});
const bundles = [];
try {
  for (const file of ['library-defs.clj', 'library-calls.clj', '../load-core.lisp']) {
    compiler.vm.mountFile('/' + file.split('/').at(-1), await fixture(file));
  }
  await compiler.vm.evaluateAsync('(load "/load-core.lisp")');
  for (const [mode, expected] of modes) {
    await compiler.vm.evaluateAsync(`(miriclj:compile-library '("/library-defs.clj" "/library-calls.clj")
        "/batch-hir.wasm" :native "/batch-native.wasm" ${mode})`);
    for (const kind of ['hir', 'native']) {
      bundles.push({mode, kind, expected, bytes: await compiler.vm.readFile(`/batch-${kind}.wasm`)});
    }
  }
} finally {compiler.close();}

for (const {mode, kind, expected, bytes} of bundles) {
  const consumer = await openNodeSession({site});
  try {
    consumer.vm.mountFile('/batch.wasm', bytes);
    await consumer.vm.evaluateAsync('(load "/batch.wasm")');
    assert.equal((await consumer.evaluate(check, {mode: kind})).value, expected, `${kind} ${mode || 'default'}`);
  } finally {consumer.close();}
}
console.log('Portable and native libraries preserve direct-linking policy across source files and fresh loads.');
