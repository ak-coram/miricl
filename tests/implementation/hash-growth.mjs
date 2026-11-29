import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const image = process.argv[2] ?? 'miricl.wasm';
const fixture = await readFile(new URL('../fixtures/hash-growth.lisp', import.meta.url), 'utf8');
const options = {eof: true};
const output = async (vm, source) => (await vm.evaluateAsync(source, options)).output.trim();

// A private shape observation makes sure these checks exercise live migration.
function tableFields(vm) {
  let lookup;
  const callback = vm.javascript.callback;
  vm.javascript.callback = function (value) {
    lookup = value;
    return callback.call(this, value);
  };
  try {
    vm.evaluate("(progn (js:callback #'hash-growth-table-object) (values))", options);
  } finally {
    vm.javascript.callback = callback;
  }
  assert.ok(lookup);
  const table = vm.vm['native-call0'](lookup);
  const type = vm.vm['core-hash-table-type'].value;
  const read = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${type}:`));
  const signature = read.split(':')[2];
  return {fields: vm.vm[read](table), signature, set: vm.vm[`core-set:${type}`], table};
}

const destination = 6;
const source = 17;
const sourceSlot = 18;
const probeStep = 19;
function activeFields(vm) {
  const record = tableFields(vm);
  const {fields} = record;
  assert.ok(fields[destination] && fields[source]);
  assert.notEqual(fields[destination], fields[source]);
  return record;
}

let vm = await loadMiricl(image);
try {
  const compiler = await output(vm, `(progn
    (setq miricl-compiler:*compile-evaluations* nil)
    (if (boundp 'miricl-compiler::*compiler-state*) miricl-compiler::*compiler-state*))`);
  await output(vm, fixture);

  assert.equal(await output(vm, '(hash-growth-default-setup 97)'), 'T');
  activeFields(vm);

  await output(vm, '(hash-growth-setup 192)');
  const {fields, signature, set, table} = activeFields(vm);
  assert.ok(fields[probeStep] > 0, 'The saved table must have a partially probed source entry.');
  const saved = vm.saveImage();
  const mutable = fields.filter((_, index) => /[A-Z]/u.test(signature[index]));
  const corruptions = [
    [[source, fields[destination]]],
    [[sourceSlot, -1]],
    [[probeStep, -1]],
    [[source, null], [sourceSlot, 2], [probeStep, 0]],
  ];
  for (const changes of corruptions) {
    const corrupted = mutable.slice();
    for (const [index, replacement] of changes) {
      assert.match(signature[index], /[A-Z]/u);
      const position = Array.from(signature.slice(0, index)).filter(letter => /[A-Z]/u.test(letter)).length;
      corrupted[position] = replacement;
    }
    let malformed;
    try {
      set(table, ...corrupted);
      malformed = vm.saveImage();
    } finally {
      set(table, ...mutable);
    }
    await assert.rejects(loadMiricl(malformed), /Invalid hash table/u);
  }
  assert.equal(await output(vm, '(hash-growth-check 192)'), 'T');
  vm.close();
  vm = await loadMiricl(saved);
  assert.equal(activeFields(vm).fields[probeStep], fields[probeStep]);
  assert.equal(await output(vm, '(hash-growth-check 192)'), 'T');
  assert.equal(await output(vm, '(hash-growth-resume 260)'), 'T');

  await output(vm, '(hash-growth-setup 97)');
  activeFields(vm);
  assert.equal(await output(vm, '(hash-growth-iterator-edits)'), 'T');
  assert.equal(await output(vm, '(hash-growth-clear-and-reuse)'), 'T');
  assert.equal(tableFields(vm).fields[source], null);

  if (vm.threads) {
    await output(vm, "(hash-growth-setup 97 'hash-growth-interrupt-test)");
    activeFields(vm);
    assert.equal(await output(vm, '(hash-growth-interrupt)'), 'T');
    assert.equal(tableFields(vm).fields[source], null);
  }

  if (compiler === ':READY') {
    await output(vm, '(hash-growth-setup 97)');
    activeFields(vm);
    assert.equal(await output(vm, `(funcall (miricl-compiler:compile-native *hash-growth-native-caller*)
                                            (hash-growth-table-object))`),
      '(80 (NIL T) (:MISSING NIL))');
  }
} finally {
  vm?.close();
}
