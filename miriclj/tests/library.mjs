import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {openNodeSession} from '../node.mjs';
import {checkLocations, checkOmitted, checkRetainedText, definitions} from './locations.mjs';

const site = process.env.MIRICLJ_TEST_SITE;
const fixture = file => fs.readFile(new URL(file, import.meta.url), 'utf8');
const check = await fixture('library-check.clj');
const modes = [
  [':direct-linking t', '[[:first 1] [:second 2] [:live 3] :replacement 5 [:second 5] [:live 6] [:first 7] [:first 8]]'],
  ['', '[[:live 1] [:live 2] [:live 3] :replacement 5 [:second 5] [:live 6] [:live-copy 7] [:first 8]]'],
  [':direct-linking nil', '[[:live 1] [:live 2] [:live 3] :replacement 5 [:second 5] [:live 6] [:live-copy 7] [:live 8]]'],
];

const compiler = await openNodeSession({site});
const bundles = [];
try {
  for (const file of ['library-defs.clj', 'library-calls.clj', '../load-core.lisp']) {
    compiler.vm.mountFile('/' + file.split('/').at(-1), await fixture(file));
  }
  await compiler.vm.evaluateAsync('(load "/load-core.lisp")');
  await assert.rejects(compiler.vm.evaluateAsync('(miriclj:compile-library "/absent.clj" "/failed.wasm")'), error => {
    assert.equal(error.diagnostic?.language, 'clojure', error.message);
    assert.equal(error.diagnostic.kind, 'io');
    assert.equal(error.diagnostic.phase, 'read-source');
    assert.equal(error.diagnostic.primary.source, '/absent.clj');
    assert.equal(error.diagnostic.primary.start, undefined);
    return true;
  });
  const file = '/library-diagnostics.clj';
  const setup = await fixture('library-diagnostics.clj');
  for (const [body, phase, fragment] of [
    ['(def x [1 2)', 'read-source', ')'],
    ['(def x (wrap 1))', 'macro-syntax-check', '(wrap 1)'],
    ['(let [quantity 4] (inc quntity))', 'compile-syntax-check', 'quntity'],
    ['(test-before-packing)', 'execution', '(throw (ex-info "Build initializer" {}))'],
  ]) {
    const text = setup + '\n' + body;
    compiler.vm.mountFile(file, text);
    await assert.rejects(compiler.vm.evaluateAsync('(miriclj:compile-library "/library-diagnostics.clj" "/failed.wasm")'),
      error => {
        const report = error.diagnostic;
        assert.equal(report?.language, 'clojure', error.message);
        assert.equal(report.operation, 'compile-file');
        assert.equal(report.phase, phase);
        assert.equal(report.primary.source, file);
        assert.equal(text.slice(report.primary.start, report.primary.end), fragment);
        if (phase === 'macro-syntax-check')
          assert.deepEqual(report.expansion.slice(-2).map(step => step.operator), ['wrap', 'check']);
        return true;
      });
  }
  compiler.vm.mountFile('/locations.clj', definitions);
  await compiler.vm.evaluateAsync('(miriclj:compile-library "/locations.clj" "/portable.wasm" :native "/native.wasm")');
  for (const kind of ['hir', 'native']) {
    bundles.push({kind, bytes: await compiler.vm.readFile(kind === 'hir' ? '/portable.wasm' : '/native.wasm')});
  }
  for (const [mode, expected] of modes) {
    await compiler.vm.evaluateAsync(`(miriclj:compile-library '("/library-defs.clj" "/library-calls.clj")
        "/batch-hir.wasm" :native "/batch-native.wasm" ${mode})`);
    for (const kind of ['hir', 'native']) {
      bundles.push({mode, kind, expected, bytes: await compiler.vm.readFile(`/batch-${kind}.wasm`)});
    }
  }
  compiler.vm.mountFile('/quiet.clj', await fixture('locations-quiet.clj'));
  await compiler.vm.evaluateAsync("(proclaim '(optimize (debug 0)))");
  await compiler.vm.evaluateAsync('(miriclj:compile-library "/quiet.clj" "/quiet-hir.wasm" :native "/quiet-native.wasm")');
  for (const kind of ['hir', 'native'])
    bundles.push({kind, quiet: true, bytes: await compiler.vm.readFile(`/quiet-${kind}.wasm`)});
} finally {compiler.close();}

for (const {mode, kind, expected, bytes, quiet} of bundles) {
  const consumer = await openNodeSession({site});
  try {
    consumer.vm.mountFile('/batch.wasm', bytes);
    await consumer.vm.evaluateAsync('(load "/batch.wasm")');
    if (quiet) await checkOmitted(consumer.evaluate, kind, 'saved.quiet', '/quiet.clj');
    else if (expected) assert.equal((await consumer.evaluate(check, {mode: kind})).value, expected, `${kind} ${mode || 'default'}`);
    else {
      checkRetainedText(consumer.vm);
      await checkLocations(consumer.evaluate, kind, 'saved.locations', '/locations.clj');
    }
  } finally {consumer.close();}
}
console.log('Portable and native libraries preserve direct-linking policy across source files and fresh loads.');
