// node tests/editor-libraries.mjs [runtime directory] [library directory]
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {loadMiricl} from '../scripts/miricl-loader.mjs';

const runtime = process.argv[2] ?? '.';
const libraries = process.argv[3] ?? runtime;
const fixture = new URL('./fixtures/editor-libraries.lisp', import.meta.url);
const parts = (await readFile(fixture, 'utf8')).split(/^;;; ([-a-z]+)\r?\n/mu);
const programs = new Map();
for (let i = 1; i < parts.length; i += 2) programs.set(parts[i], parts[i + 1]);

async function exercise(image, order) {
  const vm = await loadMiricl(path.join(runtime, image));
  async function check(name) {
    const source = programs.get(name);
    assert.ok(source, name);
    const {output} = await vm.evaluateAsync(source, {source: name + '.lisp', eof: true});
    assert.equal(output.trimEnd().split('\n').at(-1), ':OK', name + ' ' + output);
  }
  try {
    await check('base');
    let first = true;
    for (const kind of order) {
      // Only the requested file is visible at first LOAD, with no server
      // source, loader, or auxiliary library mounted in the guest.
      const file = 'miricl-' + kind + '.wasm';
      vm.mountFile('/' + file, await readFile(path.join(kind === 'asdf' ? runtime : libraries, file)));
      await check('load-' + kind);
      if (kind !== 'asdf' && first) {
        await check('first-' + kind);
        await check('retain');
        await check('utf');
        await check('mailbox');
        await check('protocol');
        // A second load must preserve the application's hook and shared
        // protocol identities without repeating the startup sequence.
        await check('load-' + kind);
        first = false;
      } else if (!first) await check('retained');
    }
    for (const checkName of ['swank', 'slynk', 'pair']) await check(checkName);
    console.log(`${image} loaded ${order.join(' then ')}.`);
  } finally { vm.close(); }
}

for (const order of [['swank', 'slynk'], ['slynk', 'swank']]) {
  await exercise('miricl.wasm', [...order, 'asdf']);
  await exercise('miricl.wasm', ['asdf', ...order]);
}
