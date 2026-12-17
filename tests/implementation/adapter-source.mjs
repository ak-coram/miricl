import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import path from 'node:path';
import {adapterSource, loaderSource} from '../../scripts/build-adapter.mjs';

// A data URL has no source directory to resolve relative imports against.
// Starting a VM exercises the filesystem adapter's deferred import too.
const bundled = source => import('data:text/javascript;base64,' + Buffer.from(source).toString('base64'));
const directory = path.dirname(process.argv[2] ?? 'miricl.wasm');
const image = await readFile(path.join(directory, 'miricl-interpreter.wasm'));

for (const terminal of [false, true]) {
  const adapter = await bundled(await adapterSource({terminal}));
  if (terminal) assert.equal(typeof adapter.runMiricl, 'function');
  else assert.equal(adapter.runMiricl, undefined);
  const vm = await adapter.Miricl.instantiate(image);
  try {
    assert.throws(() => vm.evaluate('(error "adapter test")'), adapter.MiriclError);
    assert.equal((await vm.evaluateAsync('(+ 19 23)')).output, '42\n');
  } finally { vm.close(); }
}

const loader = await bundled(await loaderSource());
const vm = await loader.loadMiricl(image, {modules: {example: {answer: 42}}});
try {
  assert.equal(vm.evaluate('(js:strict-equal (js:module-export "example" "answer") 42)').output, 'T\n');
} finally { vm.close(); }
