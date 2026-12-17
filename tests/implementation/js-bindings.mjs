// The generated package and compiled functions survive a save. The host
// supplies a fresh namespace on reload, and no getters run during setup.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const file = name => readFile(new URL('../fixtures/' + name, import.meta.url));
let image = await readFile(process.argv[2] ?? 'miricl.wasm');
for (const fresh of [true, false]) {
  let reads = 0;
  const sample = {
    default: 'default', 'upper-case': 'plain', upperCase: 'camel', URLValue: 9, value: undefined,
    detached() { return this === undefined; },
    get accessor() { ++reads; return 10; },
    advance(f) { sample.detached = () => 'replaced'; sample.value = 41; return f(sample.value); },
    Box: class {
      constructor(value) { this.value = value; }
      static inherited() { return 7; }
      read() { return this.value; }
    },
  };
  const vm = await loadMiricl(image, {modules: {sample},
    moduleMetadata: {sample: {detached: {documentation: 'Origin'}}}});
  try {
    if (fresh) {
      vm.mountFile('/bindings.lisp', await readFile(new URL('../../compatibility/js-bindings.lisp', import.meta.url)));
      vm.mountFile('/test.lisp', await file('js-bindings.lisp'));
      await vm.evaluateAsync('(load "/bindings.lisp") (load "/test.lisp") (values)', {eof: true});
      // The host can change between compiling a binding form and loading it.
      // Rejection must leave the target package usable for a corrected load.
      delete sample.value;
      assert.equal(vm.evaluate('(check-missing-export)').output, 'T\n');
      sample.value = undefined;
      assert.equal(vm.evaluate('(retry-bindings)').output, 'T\n');
    }
    assert.equal(vm.evaluate('(check-live-bindings)').output, 'T\n');
    assert.equal(vm.evaluate('(check-js-data-property)').output, 'T\n');
    assert.equal(vm.evaluate('(check-js-subclass)').output, 'T\n');
    assert.equal(reads, 0);
    image = vm.saveImage();
  } finally { vm.close(); }
}
console.log('JavaScript bindings, receivers and subclasses passed.');
