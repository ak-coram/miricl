// Verify the exact files assembled for Pages, using their published loader.
import assert from 'node:assert/strict';
import {readFile, stat} from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {gunzipSync} from 'node:zlib';
import {measureWasm} from '../scripts/wasm-size.mjs';

const root = path.resolve(process.argv[2] ?? 'public');
const file = name => path.join(root, name);
const {extractComponentCore, loadMiricl} = await import(pathToFileURL(file('miricl-loader.mjs')));
const notice = await readFile(file('editor-NOTICE.txt'), 'utf8');
assert.equal(notice, await readFile(new URL('../editor/NOTICE', import.meta.url), 'utf8'));

// Compare the compressed records themselves. The miriel worksheet and
// launcher share an image, while the other launchers preload libraries.
for (const name of ['miricl', 'miriclj', 'miriel']) {
  const command = 'bin/' + name;
  const image = (name === 'miriel' ? 'miriel/miriel' : command) + '.wasm.gz';
  const record = (await readFile(file(command), 'ascii')).match(/^#@image (.+)$/mu);
  assert.ok(record?.[1] === await readFile(file(image), 'base64'), image + ' differs from the image in ' + command);
}

// Exercise the actual Pages tree, including the relative URLs used by
// the worker to load Lisp libraries after the initial image restore.
const editor = name => pathToFileURL(file('mirimacs/' + name));
for (const name of ['index.html', 'style.css', 'browser.mjs', 'worker.mjs', 'canvas.mjs',
  'lisp.tar',
  'LICENSE', 'DEPENDENCY-LICENSES.txt']) assert.ok((await stat(editor(name))).size, name);
const {openEditor} = await import(editor('host.mjs'));
const app = await openEditor({target: 'browser', image: editor('mirimacs-browser.wasm.gz')});
try {
  assert.ok(app.frame.mode.includes('*scratch*'));
  const test = name => readFile(new URL('../mirimacs/tests/' + name, import.meta.url), 'utf8');
  await app.vm.evaluateAsync(await test('native-entry.lisp') + await test('applications.lisp'),
    {source: '/tests/applications.lisp', eof: true});
  for (const [file, expected] of [['editor.el', ':browser'], ['charset-map.el', 'charset-map-ok']]) {
    const {value} = await app.vm.evaluateElisp(await test(file), {file: '/tests/' + file, mode: 'native'});
    assert.equal(value, expected, file);
  }
} finally {app.close();}

async function download(name) {
  const raw = await readFile(file(name));
  const bytes = gunzipSync(await readFile(file(name + '.gz')), {maxOutputLength: raw.length});
  assert.ok(bytes.equals(raw), name + '.gz differs from ' + name);
  return bytes;
}

for (const name of ['miricl-swank', 'miricl-slynk', 'miriclj-nrepl']) {
  const {sections, ...sizes} = measureWasm(file(name + '.wasm.gz'));
  console.log(sizes);
}
for (const [image, command, libraries] of [
  ['miricl.wasm', 'miricl-repl.wasm', ['miricl-swank.wasm', 'miricl-slynk.wasm']],
  ['miriclj/miriclj-image.wasm.gz', 'miriclj/miriclj-repl.wasm', ['miriclj-nrepl.wasm']],
]) {
  const component = await readFile(file(command));
  const core = extractComponentCore(component, 'miricl.node-compiler', command);
  const bytes = image.endsWith('.gz') ? gunzipSync(await readFile(file(image))) : await download(image);
  assert.ok(bytes.equals(core), command + ' embeds a different compiler image');
  assert.ok(WebAssembly.validate(extractComponentCore(component, 'miricl.repl-bridge', command)));
  const guest = await loadMiricl(component);
  try {
    for (const library of libraries) guest.mountFile('/' + library, await download(library));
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
