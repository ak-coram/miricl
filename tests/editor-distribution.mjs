// Verify the exact files assembled for Pages, using their published loader.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {gunzipSync} from 'node:zlib';
import {measureWasm} from '../scripts/wasm-size.mjs';

const root = path.resolve(process.argv[2] ?? 'public');
const file = name => path.join(root, name);
const {extractComponentCore, loadMiricl} = await import(pathToFileURL(file('miricl-loader.mjs')));
const notice = await readFile(file('editor-NOTICE.txt'), 'utf8');
assert.equal(notice, await readFile(new URL('../editor/NOTICE', import.meta.url), 'utf8'));

for (const name of ['miricl-swank', 'miricl-slynk', 'miriclj-nrepl']) {
  const {sections, ...sizes} = measureWasm(file(name + '.wasm'), {compression: 'published'});
  console.log(sizes);
}
for (const [image, command, libraries] of [
  ['miricl.wasm', 'miricl-repl.wasm', ['miricl-swank.wasm', 'miricl-slynk.wasm']],
  ['miriclj/miriclj-image.wasm.gz', 'miriclj/miriclj-repl.wasm', ['miriclj-nrepl.wasm']],
]) {
  const component = await readFile(file(command));
  const core = extractComponentCore(component, 'miricl.node-compiler', command);
  const bytes = await readFile(file(image));
  assert.ok((image.endsWith('.gz') ? gunzipSync(bytes) : bytes).equals(core), command + ' embeds a different compiler image');
  assert.ok(WebAssembly.validate(extractComponentCore(component, 'miricl.repl-bridge', command)));
  const guest = await loadMiricl(component);
  try {
    for (const library of libraries) guest.mountFile('/' + library, await readFile(file(library)));
    if (image.endsWith('.gz')) {
      assert.equal((await guest.evaluateClojure("(resolve 'nrepl.server/start-server)")).value, 'nil');
      assert.equal((await guest.evaluateClojure('(miriclj/load-library "/miriclj-nrepl.wasm")')).value, 'true');
      assert.notEqual((await guest.evaluateClojure("(resolve 'nrepl.server/start-server)")).value, 'nil');
    } else {
      const fixture = await readFile(new URL('./fixtures/editor-libraries.lisp', import.meta.url), 'utf8');
      const parts = fixture.split(/^;;; ([-a-z]+)\r?\n/mu);
      for (const test of ['base', 'load-swank', 'load-slynk', 'pair']) {
        const {output} = await guest.evaluateAsync(parts[parts.indexOf(test) + 1], {eof: true});
        assert.equal(output.trimEnd().split('\n').at(-1), ':OK', test);
      }
    }
  } finally {guest.close();}
  console.log(command + ' matched the published browser image and loaded its editor libraries.');
}
