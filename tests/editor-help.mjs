// node tests/editor-help.mjs [runtime directory] [library directory]
// The compiler, help libraries, and restored guest each see only their
// necessary inputs. No MetaSpec files or original source on the reader.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {loadMiricl} from '../scripts/miricl-loader.mjs';

const runtime = process.argv[2] ?? '.';
const libraries = process.argv[3] ?? runtime;
const image = path.join(runtime, 'miricl.wasm');
const fixture = new URL('./fixtures/editor-help.lisp', import.meta.url);
const parts = (await readFile(fixture, 'utf8')).split(/^;;; ([-a-z]+)\r?\n/mu);
const programs = new Map();
for (let i = 1; i < parts.length; i += 2) programs.set(parts[i], parts[i + 1]);

async function check(vm, name) {
  const {output} = await vm.evaluateAsync(programs.get(name), {source: name + '.lisp', eof: true});
  assert.equal(output.trimEnd().split('\n').at(-1), ':OK', name + ' ' + output);
}

const compiler = await loadMiricl(image);
let definitions;
try {
  compiler.mountFile('/shop.lisp', programs.get('definitions'));
  await check(compiler, 'compile');
  definitions = await compiler.readFile('/shop.wasm');
} finally { compiler.close(); }

for (const order of [['swank', 'slynk'], ['slynk', 'swank']]) {
  const guest = await loadMiricl(image);
  let snapshot;
  try {
    guest.mountFile('/shop.wasm', definitions);
    await check(guest, 'setup');
    for (const kind of order) {
      const file = 'miricl-' + kind + '.wasm';
      guest.mountFile('/' + file, await readFile(path.join(libraries, file)));
      await check(guest, 'load-' + kind);
      if (kind === order[0]) {
        await check(guest, 'retain');
        await check(guest, 'checks');
        await check(guest, kind);
      }
    }
    for (const kind of order) await check(guest, kind);
    if (order[0] === 'swank') snapshot = guest.saveImage();
    await check(guest, 'modify');
  } finally { guest.close(); }
  if (snapshot) {
    const restored = await loadMiricl(snapshot);
    try {
      for (const kind of order) await check(restored, kind);
      await check(restored, 'modify');
    } finally { restored.close(); }
  }
  console.log('Offline live help and signatures passed with ' + order.join(' then ') + '.');
}
