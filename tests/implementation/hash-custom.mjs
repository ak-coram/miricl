import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {readFile} from 'node:fs/promises';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const [image = 'miricl.wasm', wasi] = process.argv.slice(2);
const fixture = name => readFile(new URL(`../fixtures/${name}`, import.meta.url), 'utf8');
const source = await fixture('hash-custom.lisp');
const options = {eof: true};
let vm = await loadMiricl(image);
try {
  const compiler = vm.evaluate(`(progn
    (setq miricl-compiler:*compile-evaluations* nil)
    (cond ((not (fboundp 'miricl-compiler::ensure-compiler)) :unavailable)
          ((eq miricl-compiler::*compiler-state* :cold)
           (setq miricl-compiler::*compiler-state* :interpreted))
          (t miricl-compiler::*compiler-state*)))`, options).output.trim();
  assert.equal((await vm.evaluateAsync(source, options)).output.trim(), ':HASH-CUSTOM-OK');
  if (compiler === ':READY') {
    assert.equal(vm.evaluate(`(hash-custom-native-exit
      (miricl-compiler:compile-native *hash-custom-throwing-callback*))`, options).output.trim(),
      'T');
    assert.equal(vm.evaluate(`(funcall (miricl-compiler:compile-native *hash-custom-native-caller*)
                              (make-hash-table :hash-function
                                (lambda (key) (values key :ignored :ignored))))`, options).output.trim(),
      '(NIL (NIL T) (:MISSING NIL))');
  }
  if (compiler !== ':UNAVAILABLE') {
    vm.mountFile('/hash-custom-fasl-input.lisp',
      new TextEncoder().encode(await fixture('hash-custom-fasl-input.lisp')));
    assert.equal((await vm.evaluateAsync(await fixture('hash-custom-fasl.lisp'), options)).output.trim(),
      ':HASH-CUSTOM-FASL-OK');
  }

  vm.evaluate(await fixture('hash-custom-image.lisp'), options);
  const saved = vm.saveImage();
  vm.close();
  vm = await loadMiricl(saved);
  assert.equal(vm.evaluate('(hash-custom-image-check)', options).output.trim(), 'T');
  await rejectMalformedDescriptor(vm);
} finally {
  vm?.close();
}

if (wasi) {
  const result = spawnSync(process.env.WASMTIME ?? 'wasmtime',
    ['run', '-W', 'stack-switching=y', '-S', 'p3=y', '-S', 'http=y', wasi], {input: source + '\n(miricl:quit)\n', encoding: 'utf8', timeout: 30000});
  if (result.error) throw result.error;
  assert.equal(result.status, 0, result.stderr);
  assert.match(result.stdout, /:HASH-CUSTOM-OK/u, result.stdout + result.stderr);
}

async function rejectMalformedDescriptor(vm) {
  let lookup;
  const callback = vm.javascript.callback;
  vm.javascript.callback = function (value) {
    lookup = value;
    return callback.call(this, value);
  };
  try {
    vm.evaluate("(progn (js:callback #'hash-custom-image-objects) (values))", options);
  } finally {
    vm.javascript.callback = callback;
  }
  assert.ok(lookup, 'The fixture supplied its table and captured hash.');
  const objects = vm.javascript.link(3, lookup);
  const table = vm.javascript.link(0, objects);
  const hash = vm.javascript.link(0, vm.javascript.link(1, objects));
  const type = vm.vm['core-hash-table-type'].value;
  const read = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${type}:`));
  const signature = read.split(':')[2];
  const fields = vm.vm[read](table).filter((_, index) => /[A-Z]/u.test(signature[index]));
  const hashIndex = fields.indexOf(hash);
  assert.ok(hashIndex >= 0, 'The captured hash is a mutable graph field.');
  const set = vm.vm[`core-set:${type}`];
  const corrupted = fields.slice();
  corrupted[hashIndex] = 7;
  let malformed;
  try {
    set(table, ...corrupted);
    malformed = vm.saveImage();
  } finally {
    set(table, ...fields);
  }
  await assert.rejects(loadMiricl(malformed), /Invalid hash table/u);
  assert.equal(vm.evaluate('(hash-custom-image-check)', options).output.trim(), 'T');
}
