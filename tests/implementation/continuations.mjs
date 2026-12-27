import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {dirname, join} from 'node:path';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const image = process.argv[2] ?? 'miricl.wasm';
const interpreter = join(dirname(image), 'miricl-interpreter.wasm');
const [source, load, file, check] = (await readFile(new URL('./continuations.lisp', import.meta.url), 'utf8'))
  .split(/^;;; (?:load|file|check)\r?\n/mu);

async function run(vm, program) {
  const result = await vm.evaluateAsync(program, {eof: true});
  assert.ok(!(result.aborted || result.error || result.incomplete), result.output);
  return result.output.trim();
}

for (const mode of ['compiler-free', 'compiled', 'file']) {
  const vm = await loadMiricl(mode === 'compiler-free' ? interpreter : image);
  try {
    vm.mountFile('/continuations.lisp', source);
    await run(vm, mode === 'file' ? file : load);
    assert.equal(await run(vm, check), 'T');
    if (mode === 'file') {
      const restored = await loadMiricl(vm.saveImage());
      try {assert.equal(await run(restored, check), 'T');} finally {restored.close();}
    }
  } finally {vm.close();}
}
console.log('Scoped continuation checks passed.');
