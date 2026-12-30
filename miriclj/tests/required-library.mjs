import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {openNodeSession} from '../node.mjs';

const site = process.argv[2] ?? process.env.MIRICLJ_TEST_SITE;
const fixture = file => fs.readFile(new URL(file, import.meta.url), 'utf8');
async function verify(session, mode, stage, file = 'bundle/check.clj') {
  const result = await session.evaluate(await fixture(file), {mode, file}).catch(error => {
    throw new Error(stage + ' failed, ' + error.message + '\n' + error.output);
  });
  assert.equal(result.value, ':bundle-passed', stage + '\n' + result.output);
  assert.equal(result.namespace, 'replay.app', stage);
  const flag = await session.evaluate('compiling?', {mode});
  assert.equal(flag.value, String(stage === 'compile'), stage);
}

const bundles = new Map();
const compiler = await openNodeSession({site});
try {
  compiler.vm.mountFile('/load-core.lisp', await fixture('../load-core.lisp'));
  for (const file of ['deps.edn', 'entry.clj', 'src/replay/outer.clj', 'src/replay/leaf.cljc', 'src/replay/bound.clj'])
    compiler.vm.mountFile('/' + file, await fixture('bundle/' + file));
  compiler.vm.mountFile('/src/other/retry.clj', await fixture('project/src/other/retry.clj'));
  await compiler.vm.evaluateAsync('(load "/load-core.lisp")');
  compiler.vm.mountFile('/caught.clj', await fixture('bundle/caught.clj'));
  for (const stage of ['read', 'compile']) {
    compiler.vm.mountFile('/src/replay/incomplete.clj', await fixture(`bundle/broken-${stage}.clj`));
    await assert.rejects(compiler.vm.evaluateAsync('(miriclj:compile-library "/caught.clj" "/failed.wasm")'),
      /Cannot bundle src\/replay\/incomplete\.clj after a caught dependency/);
    await compiler.vm.evaluateAsync('(assert (null (probe-file "/failed.wasm")))');
  }
  await compiler.vm.evaluateAsync('(miriclj:compile-library "/entry.clj" "/hir.wasm" :native "/native.wasm" :direct-linking t)');
  await verify(compiler, 'hir', 'compile');
  for (const mode of ['hir', 'native'])
    bundles.set(mode, await compiler.vm.readFile('/' + mode + '.wasm'));
} finally {compiler.close();}

for (const [mode, bytes] of bundles) {
  // The receiving VM has neither deps.edn nor any application source.
  const consumer = await openNodeSession({site});
  try {
    consumer.vm.mountFile('/bundle.wasm', bytes);
    await consumer.vm.evaluateAsync('(load "/bundle.wasm")');
    await verify(consumer, mode, mode + ' replay');
    await consumer.vm.evaluateAsync('(load "/bundle.wasm")');
    await verify(consumer, mode, mode + ' reload', 'bundle/reload.clj');
  } finally {consumer.close();}
}
console.log('Portable and native libraries replay nested requires in order with the original namespace and file.');
