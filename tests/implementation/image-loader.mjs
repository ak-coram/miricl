// Distribution images carry their matching JavaScript adapter, including the
// compiler-free image. The generic launcher executes it only when requested.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipSync} from 'node:zlib';
import {loadMiricl, getMiriclAdapter, extractComponentCore} from '../../scripts/miricl-loader.mjs';
import {Miricl as SuppliedMiricl} from '../../scripts/miricl.mjs';

const image = process.argv[2] ?? 'miricl.wasm';
const scripting = path.join(path.dirname(image), 'miricl-interpreter.wasm');
const sectionName = 'miricl.adapter.gz';
const compilerSection = 'miricl.node-compiler';
const bridgeSection = 'miricl.repl-bridge';
const coreImageVersion = 2;
const word = value => {
  const bytes = [];
  do {const byte = value & 127; value >>>= 7; bytes.push(byte | (value ? 128 : 0));} while (value);
  return bytes;
};
const section = (bytes, name, payload) => {
  const text = new TextEncoder().encode(name), body = Uint8Array.from([...word(text.length), ...text, ...payload]);
  const prefix = Uint8Array.from([0, ...word(body.length)]), output = new Uint8Array(bytes.length + prefix.length + body.length);
  output.set(bytes); output.set(prefix, bytes.length); output.set(body, bytes.length + prefix.length);
  return output;
};
const graphImage = (vm, bytes, count, headers, columns) => {
  const roots = Object.keys(vm.vm).find(name => name.startsWith('core-roots:')).split(':')[1];
  // Root the first object so malformed fields reach graph and storage validation.
  const values = Array.from(roots, (_, slot) => slot === roots.indexOf('r') ? 2 : 0);
  const streams = [headers, ...columns].flatMap(data => [...word(data.length), ...data]);
  return section(bytes, 'miricl.core', Uint8Array.from([coreImageVersion, ...values, ...word(count), ...streams]));
};
// Exercise the current image graph boundary independently of the outer Wasm
// validator. A runtime-owned layout supplies an immutable reference field.
const malformedImmutableImage = (vm, bytes, reference) => {
  const [indexType] = vm.vm['core-function-binding-layout']();
  const type = Object.keys(vm.vm).map(name => name.split(':')).find(([kind, id, signature]) =>
    kind === 'core-read' && Number(id) !== indexType && signature?.includes('r') && !signature.includes('e'));
  assert.ok(type, 'The runtime exposes an immutable reference layout.');
  const slot = type[2].indexOf('r');
  // A repeat of the field's initial base selects object 1. Discovery selects object 2.
  return graphImage(vm, bytes, 1, [0, ...word(Number(type[1])), ...word(2 ** slot)], [[reference]]);
};
const checkBindings = vm => assert.equal(vm.evaluate('(check-image-function-bindings)', {eof: true}).output, 'T\n');

async function rejectMalformedColumns(vm, original) {
  const [, slotsType, pagesType] = vm.vm['core-function-binding-layout']();
  const wideType = vm.vm['core-blocks-type'].value;
  const array = (type, columns) => graphImage(vm, original, 1, [0, ...word(type)], columns);
  await assert.rejects(loadMiricl(array(slotsType, [[3], []])), /Invalid array length/u);
  // Two discoveries exceed the graph. The intervening NIL and immediate
  // consume slots without discovering objects.
  await assert.rejects(loadMiricl(graphImage(vm, original, 2, [0, ...word(slotsType), 1],
    [[4, 0], [2, 0, 1, 2]])), /Invalid object reference/u);
  // A reference to the directory itself is in range but has the wrong type.
  await assert.rejects(loadMiricl(array(pagesType, [[1], [4]])), /Invalid symbol index page/u);
  await assert.rejects(loadMiricl(array(slotsType, [[1], [128]])), /Truncated Miricl image/u);
  await assert.rejects(loadMiricl(array(slotsType, [[0], [1]])), /Unexpected data after Miricl image/u);
  await assert.rejects(loadMiricl(array(wideType, [[1], [0]])), /Invalid array length/u);
  await assert.rejects(loadMiricl(array(wideType, [[2], [5, 0]])), /Invalid numeric field/u);
  // One occupied byte position needs a byte from each half of the 64-bit word.
  await assert.rejects(loadMiricl(array(wideType, [[2], [1, 0], [31]])), /Truncated Miricl image/u);
  checkBindings(vm);
}

async function rejectMalformedFunctionIndexes(vm, original) {
  const core = vm.vm;
  const [indexType, slotsType, pagesType, ordinary, setter] =
    core['core-function-binding-layout']();
  // A non-NIL immediate is not typed index storage or a typed directory page.
  await assert.rejects(loadMiricl(graphImage(vm, original, 1, [0, ...word(indexType), 3], [[1], [1]])),
    /Invalid symbol index storage/u);
  const readRoots = core[Object.keys(core).find(name => name.startsWith('core-roots:'))];
  const readIndex = core[Object.keys(core).find(name => name.startsWith(`core-read:${indexType}:`))];
  const arrayLength = (type, object) => core[`core-array:${type}:r`](object);
  const roots = readRoots();
  const [dense, pages] = readIndex(roots[setter]);
  for (const type of new Set([pagesType, core['core-object-type'](pages)])) {
    await assert.rejects(loadMiricl(graphImage(vm, original, 1, [0, ...word(type)], [[1], [1]])),
      /Invalid symbol index page/u);
  }
  const [ordinaryDense, ordinaryPages] = readIndex(roots[ordinary]);
  const makeIndex = (dense, pages) => {
    const index = core[`core-new:${indexType}`](dense);
    core[`core-set:${indexType}`](index, pages);
    return index;
  };
  const readPage = slot => core[`core-read:${pagesType}`](pages, slot);
  const writePage = (slot, value) => core[`core-set:${pagesType}`](pages, slot, value);
  const slots = Array.from({length: arrayLength(pagesType, pages)}, (_, slot) => slot);
  const occupied = slots.find(slot => readPage(slot) !== null), empty = slots.find(slot => readPage(slot) === null);
  assert.ok(occupied !== undefined && empty !== undefined, 'The SETF fixture occupies a sparse page.');
  const page = readPage(occupied);
  const shortDense = core[`core-new:${slotsType}`](arrayLength(slotsType, dense) - 1);
  const shortPage = core[`core-new:${slotsType}`](arrayLength(slotsType, page) - 1);
  const privateValue = core[`core-new:${slotsType}`](0);
  // The canonical table has ordinary and SETF slots for each dense symbol.
  // Identify it by its live builtin identities, allowing new roots and IDs.
  const canonicalLength = 2 * arrayLength(slotsType, ordinaryDense);
  const readSlot = core[`core-read:${slotsType}`];
  const canonical = roots.findIndex(root => root && typeof root === 'object' &&
    core['core-object-type'](root) === core['core-object-type'](ordinaryDense) &&
    arrayLength(slotsType, root) === canonicalLength &&
    Array.from({length: canonicalLength / 2}, (_, id) => id).some(id => {
      const callable = readSlot(root, 2 * id);
      return callable !== null && callable === readSlot(ordinaryDense, id);
    }));
  assert.ok(canonical >= 0, 'Locate the restored canonical builtin table.');
  const writeSlot = core[`core-set:${slotsType}`];
  const wrongSlots = core[`core-new:${slotsType}`](canonicalLength);
  const rejectCanonical = invalid => {
    const incoming = roots.slice();
    incoming[canonical] = invalid;
    assert.equal(core['core-set-roots'](...incoming), canonical + 1);
    assert.equal(readRoots()[canonical], roots[canonical]);
    checkBindings(vm);
  };
  rejectCanonical(shortDense);
  writeSlot(wrongSlots, 0, privateValue);
  rejectCanonical(wrongSlots);
  let slot = 0;
  while (readSlot(roots[canonical], slot) === null) slot++;
  writeSlot(wrongSlots, 0, null);
  writeSlot(wrongSlots, slot ^ 1, readSlot(roots[canonical], slot));
  rejectCanonical(wrongSlots);
  const alternate = makeIndex(ordinaryDense, ordinaryPages);
  for (const malformed of [null, privateValue, makeIndex(shortDense, pages)]) {
    const incoming = roots.slice();
    incoming[ordinary] = alternate;
    incoming[setter] = malformed;
    assert.equal(core['core-set-roots'](...incoming), setter + 1);
    assert.equal(readRoots()[ordinary], roots[ordinary], 'Rejected roots are unpublished.');
    checkBindings(vm);
  }
  const originalValue = core[`core-read:${slotsType}`](dense, 0);
  const writeDense = value => core[`core-set:${slotsType}`](dense, 0, value);
  for (const [poison, recover, message] of [
    [() => writePage(empty, page), () => writePage(empty, null), /Aliased SETF function binding storage/u],
    [() => writePage(occupied, shortPage), () => writePage(occupied, page), /Invalid SETF function bindings/u],
    [() => writeDense(privateValue), () => writeDense(originalValue), /Invalid SETF function bindings/u],
  ]) {
    let saved;
    try {poison(); saved = vm.saveImage();} finally {recover();}
    await assert.rejects(loadMiricl(saved), message);
    checkBindings(vm);
  }
}
async function rejectAliasedHashImages(vm) {
  vm.evaluate(`(progn
    (defparameter *hash-image-alias-fixture*
      (let ((one (ash 1 100)))
        (vector (make-hash-table :test 'equal) (make-hash-table :test 'equal) nil
                (vector 0 1.0 1.5 1/2 (/ (1+ one) one) -1/2 (ash 1 40))
                (cons -1 *embedded-image-key*) (copy-seq "packed")
                (make-array 3 :element-type 'bit :adjustable t))))
    (dotimes (index 2)
      (setf (gethash :key (svref *hash-image-alias-fixture* index)) :value))
    (values))`, {eof: true});
  let lookup;
  const callback = vm.javascript.callback;
  vm.javascript.callback = function (value) {
    lookup = value;
    return callback.call(this, value);
  };
  try {
    vm.evaluate('(progn (js:callback (lambda () *hash-image-alias-fixture*)) (values))', {eof: true});
  } finally {vm.javascript.callback = callback;}
  assert.ok(lookup, 'The callback supplied the fixture lookup.');

  const core = vm.vm;
  const type = value => core['core-object-type'](value);
  const fields = value => {
    const name = Object.keys(core).find(name => name.startsWith(`core-read:${type(value)}:`));
    const signature = name.split(':')[2];
    return {values: core[name](value), mutable: index => /[A-Z]/u.test(signature[index])};
  };
  const setSlot = (array, index, value) => core[`core-set:${type(array)}`](array, index, value);
  const fixture = vm.javascript.link(3, lookup);
  const fixtureData = fixture;
  const read = core[`core-read:${type(fixtureData)}`];
  const left = read(fixtureData, 0), right = read(fixtureData, 1);
  const numerics = read(fixtureData, 3);
  const [zero, oneFloat, floatSize, half, aboveOne, negativeHalf, boxed] =
    Array.from({length: 7}, (_, index) => read(numerics, index));
  // Exercise a cons whose hash and CAR could be mistaken for a weak-table
  // header and mode. This pair has never been a key in a hash table.
  const pair = read(fixtureData, 4);
  const [, car, cdr] = fields(pair).values;
  const hashTag = fields(left).values[0] & 63;
  core[`core-set:${type(pair)}`](pair, hashTag, car, cdr);
  const leftFields = fields(left);
  const withMetadata = (rehash, threshold) => {
    const values = leftFields.values.slice();
    values[8] = rehash;
    values[9] = threshold;
    const table = core[`core-new:${type(left)}`](...values.filter((_, index) => !leftFields.mutable(index)));
    core[`core-set:${type(left)}`](table, ...values.filter((_, index) => leftFields.mutable(index)));
    return table;
  };
  for (const [rehash, threshold] of [[numerics, half], [boxed, numerics], [zero, half], [oneFloat, half],
    [half, half], [floatSize, aboveOne], [floatSize, negativeHalf]]) {
    assert.equal(core['hash-validate-restored'](withMetadata(rehash, threshold)), 0);
  }
  for (const [rehash, threshold] of [[boxed, zero], [floatSize, oneFloat], [boxed, half]]) {
    assert.equal(core['hash-validate-restored'](withMetadata(rehash, threshold)), 1);
  }
  assert.equal(vm.evaluate(`(handler-case
    (make-hash-table :rehash-threshold (cl::bits-float #x7ff8000000000000 0d0))
    (type-error () t))`).output, 'T\n', 'The constructor rejects unordered thresholds.');
  const [leftDescriptor, , , , , leftPairs] = core['hash-restored-storage'](left);
  const [rightDescriptor, , , , , rightPairs] = core['hash-restored-storage'](right);
  assert.ok(leftDescriptor && rightDescriptor && leftPairs && rightPairs);
  const ordinaryVector = read(fixtureData, 5);
  const packed = fields(ordinaryVector);
  const rawBlocks = packed.values[3];
  const duplicate = core[`core-new:${type(ordinaryVector)}`](...packed.values.filter((_, i) => !packed.mutable(i)));
  const owner = read(fixtureData, 6);
  const ownerFields = fields(owner).values;
  const shape = ownerFields[7];
  const dimension = core[`core-read:${type(shape)}`](shape, 0);
  const rightFields = fields(right);
  const setDescriptor = descriptor => {
    rightFields.values[6] = descriptor;
    core[`core-set:${type(right)}`](right, ...rightFields.values.filter((_, index) => rightFields.mutable(index)));
  };
  for (const [poison, recover, error] of [
    [() => setDescriptor(leftDescriptor), () => setDescriptor(rightDescriptor), /shared private storage/u],
    [() => setSlot(rightDescriptor, 2, leftPairs), () => setSlot(rightDescriptor, 2, rightPairs),
      /shared private storage/u],
    [() => setSlot(fixtureData, 2, leftPairs), () => setSlot(fixtureData, 2, null), /aliased private storage/u],
    [() => setSlot(fixtureData, 2, rawBlocks), () => setSlot(fixtureData, 2, null),
      /packed vector storage ownership/u],
    [() => setSlot(shape, 0, dimension + 128), () => setSlot(shape, 0, dimension), /Invalid array header/u],
    [() => setSlot(fixtureData, 2, ownerFields[4]), () => setSlot(fixtureData, 2, null),
      /packed vector storage ownership/u],
    [() => setSlot(fixtureData, 2, duplicate), () => setSlot(fixtureData, 2, null),
      /Invalid packed vector/u],
  ]) {
    let saved;
    try {
      poison();
      assert.equal(core['hash-validate-restored'](left), 1, 'The left table passes local validation.');
      assert.equal(core['hash-validate-restored'](right), 1, 'The right table passes local validation.');
      saved = vm.saveImage();
    } finally {recover();}
    await assert.rejects(loadMiricl(saved), error);
    assert.equal(vm.evaluate(`(eq :value (gethash :key (svref *hash-image-alias-fixture* 1)))`).output, 'T\n',
      'Rejecting the aliased image leaves the live worker usable.');
  }
}
const header = Uint8Array.from([0,97,115,109,1,0,0,0]);
const functionBindings = await fs.readFile(new URL('../fixtures/image-function-bindings.lisp', import.meta.url), 'utf8');
const wideValues = await fs.readFile(new URL('../fixtures/image-wide-values.lisp', import.meta.url), 'utf8');
const fake = gzipSync('export const Miricl = {instantiate() {return {};}}');
await assert.rejects(getMiriclAdapter(header), /embedded MIRICL JavaScript adapter/u);
await assert.rejects(getMiriclAdapter(section(section(header, sectionName, fake), sectionName, fake)), /one embedded/u);
await assert.rejects(getMiriclAdapter(section(header, sectionName, Uint8Array.of(1,2,3))));
await assert.rejects(getMiriclAdapter(section(header, sectionName, gzipSync(Uint8Array.of(255)))));
await assert.rejects(getMiriclAdapter(section(header, sectionName, gzipSync('export const other = true;'))), /does not export Miricl/u);
await assert.rejects(getMiriclAdapter(null), TypeError);
const trigger = gzipSync('globalThis.embeddedAdapterExecuted = true; export const Miricl = {instantiate() {return {};}}');
globalThis.embeddedAdapterExecuted = false;
await assert.rejects(getMiriclAdapter(section(Uint8Array.from([...header,1,1,255]), sectionName, trigger)), WebAssembly.CompileError);
assert.equal(globalThis.embeddedAdapterExecuted, false, 'Malformed Wasm is rejected before embedded JavaScript executes.');
await assert.rejects(SuppliedMiricl.instantiate(section(header, sectionName, trigger)), TypeError);
assert.equal(globalThis.embeddedAdapterExecuted, false, 'An explicitly supplied adapter does not execute an embedded replacement.');
delete globalThis.embeddedAdapterExecuted;

for (const filename of [image, scripting]) {
  const original = new Uint8Array(await fs.readFile(filename));
  const module = await WebAssembly.compile(original);
  const sections = WebAssembly.Module.customSections(module, sectionName);
  assert.equal(sections.length, 1, filename + ': matching adapter is embedded');
  assert.deepEqual(WebAssembly.Module.customSections(module, bridgeSection), [], filename + ': terminal relay is separate');
  let vm = await loadMiricl(filename);
  try {
    assert.equal(vm.evaluate('(+ 19 23)').output, '42\n');
    assert.equal(typeof vm.adapter.Miricl, 'function');
    assert.throws(() => vm.evaluate('(error "embedded adapter error")'), vm.adapter.MiriclError);
    assert.equal(vm.evaluate('(+ 19 23)').output, '42\n', 'Lisp errors leave the loaded image usable.');
    await vm.evaluateAsync(functionBindings, {eof: true});
    checkBindings(vm);
    vm.evaluate(`(progn (defparameter *embedded-image-value* 42)
      (defparameter *embedded-image-key* (list :retained-key))
      (defparameter *embedded-image-graph*
        (let* ((shared (list :shared))
               (graph (vector shared shared *embedded-image-key* nil)))
          (setf (cdr shared) shared
                (svref graph 3) (vector graph nil -17 graph shared 23 nil graph))
          graph))
      (defparameter *embedded-vector-keys*
        (let ((a (vector :same)) (b (vector :same))
              (eq-table (make-hash-table :test 'eq)) (eql-table (make-hash-table :test 'eql)))
          (dolist (table (list eq-table eql-table))
            (setf (gethash a table) :first (gethash b table) :second)
            (dotimes (i 128) (setf (gethash i table) i)))
          (setf (svref a 0) a)
          (vector a b eq-table eql-table)))
      (defparameter *embedded-image-weak-key*
        (js:make-weak-hash-table :test #'eq :weakness :key
          :rehash-size (ash 1 40) :rehash-threshold 0.25d0))
      (defparameter *embedded-image-weak-value*
        (js:make-weak-hash-table :test #'eq :weakness :value))
      (defparameter *embedded-image-strong*
        (let ((one (ash 1 100)))
          (make-hash-table :test 'eq :rehash-size one :rehash-threshold (/ (1- one) one))))
      (setf (gethash *embedded-image-key* *embedded-image-weak-key*) *embedded-image-graph*
            (gethash :retained-value *embedded-image-weak-value*) *embedded-image-graph*
            (gethash *embedded-image-key* *embedded-image-strong*) *embedded-image-graph*
            (gethash *embedded-image-graph* *embedded-image-strong*) *embedded-image-strong*
            (gethash nil *embedded-image-strong*) nil)
      (values))`, {eof: true});
    if (filename === image) {
      assert.equal(vm.evaluate(`(let ((f (miricl-compiler:compile-native
        '(lambda (x) (declare (type integer x)) (+ x 2)))))
        (and (compiled-function-p f) (= (funcall f 40) 42)))`).output, 'T\n');
      const fixture = await fs.readFile(new URL('../fixtures/fasl-load-context.lisp', import.meta.url), 'utf8');
      assert.equal((await vm.evaluateAsync(fixture, {eof: true})).output, 'T\n',
        'Nested compiled LOAD preserves the outer reconstruction context and shared literal graph.');
      await rejectMalformedFunctionIndexes(vm, original);
      await rejectAliasedHashImages(vm);
    }
    for (const [reference, reason] of [[4, /Invalid immutable reference/u], [2, /Invalid object reference/u]]) {
      await assert.rejects(loadMiricl(malformedImmutableImage(vm, original, reference)),
        reason);
      assert.equal(vm.evaluate('(+ 19 23)').output, '42\n', 'A malformed image leaves the current worker usable.');
    }
    await rejectMalformedColumns(vm, original);
    await vm.evaluateAsync(wideValues, {eof: true});
    const saved = vm.saveImage();
    assert.deepEqual(WebAssembly.Module.customSections(await WebAssembly.compile(saved), sectionName), sections,
      'Saving retains the matching adapter without duplicating it.');
    vm.close(); vm = null;
    vm = await loadMiricl(new Blob([gzipSync(saved)]));
    assert.equal(vm.evaluate('(check-image-wide-values)').output, 'T\n',
      'Double-float bit patterns and packed unsigned elements survive restoration.');
    checkBindings(vm);
    if (filename === image)
      assert.equal(vm.evaluate(`(let ((pair (svref *hash-image-alias-fixture* 4)))
        (and (= (car pair) -1) (eq (cdr pair) *embedded-image-key*)))`).output, 'T\n',
        'Weak tracing preserves both fields of a cons with a colliding hash.');
    assert.equal(vm.evaluate(`(let* ((keys *embedded-vector-keys*) (a (svref keys 0)) (b (svref keys 1)))
      (and (eq (svref a 0) a) (eq (svref b 0) :same)
        (every (lambda (table)
          (and (eq (gethash a table) :first) (eq (gethash b table) :second)))
          (list (svref keys 2) (svref keys 3)))))`).output, 'T\n',
      'A mutated cyclic vector and a distinct vector remain separate keys after growth and restore.');
    assert.equal(vm.evaluate('*embedded-image-value*').output, '42\n', 'The embedded adapter restores saved state.');
    assert.equal(vm.evaluate(`(let ((graph *embedded-image-graph*))
      (and (eq (svref graph 0) (svref graph 1))
        (eq (cdr (svref graph 0)) (svref graph 0))
        (eq (svref graph 2) *embedded-image-key*)
        (eq (js:hash-table-weakness *embedded-image-weak-key*) :key)
        (eq (js:hash-table-weakness *embedded-image-weak-value*) :value)
        (= (hash-table-rehash-size *embedded-image-weak-key*) (ash 1 40))
        (= (hash-table-rehash-threshold *embedded-image-weak-key*) 0.25d0)
        (= (hash-table-rehash-size *embedded-image-strong*) (ash 1 100))
        (let ((one (ash 1 100)))
          (= (hash-table-rehash-threshold *embedded-image-strong*) (/ (1- one) one)))
        (eq (gethash *embedded-image-key* *embedded-image-weak-key*) graph)
        (eq (gethash :retained-value *embedded-image-weak-value*) graph)
        (eq (gethash *embedded-image-key* *embedded-image-strong*) graph)
        (eq (gethash graph *embedded-image-strong*) *embedded-image-strong*)
        (equal '(nil t) (multiple-value-list (gethash nil *embedded-image-strong* :missing)))))`, {eof: true}).output,
      'T\n', 'Restoration preserves strong and weak tables, sharing and mutable cycles.');
    assert.equal(vm.evaluate(`(let* ((graph *embedded-image-graph*) (nested (svref graph 3)))
      (and (eq (svref nested 0) graph) (null (svref nested 1)) (= (svref nested 2) -17)
           (eq (svref nested 3) graph) (eq (svref nested 4) (svref graph 0))
           (= (svref nested 5) 23) (null (svref nested 6)) (eq (svref nested 7) graph)
           (progn (setf (svref (svref nested 3) 1) :changed)
                  (eq (svref graph 1) :changed))))`).output, 'T\n',
      'References across NIL and signed immediates preserve mutable aliases between nested vectors.');
  } finally {vm?.close();}
}

// Development helpers must be bundled too: relative imports cannot resolve from
// the adapter's data URL. Use an inert socket so this test starts no connection.
const previousSocket = globalThis.WebSocket;
class Socket {
  static OPEN = 1;
  constructor() {this.readyState = 0; this.bufferedAmount = 0;}
  close() {this.readyState = 3; this.onclose?.();}
  send() {}
}
globalThis.WebSocket = Socket;
let development;
try {
  development = await loadMiricl(image, {dev: {filesystem: 'http://127.0.0.1:8000/'}});
  assert.ok(development.dev.filesystem, 'The embedded adapter includes both development providers.');
  assert.equal((await development.evaluateAsync('(+ 19 23)')).output, '42\n');
} finally {development?.close(); globalThis.WebSocket = previousSocket;}

// The shared component reader selects the intended top-level core and rejects
// malformed framing even after finding it.
const componentHeader = Uint8Array.of(0,97,115,109,13,0,1,0);
const core = section(header, sectionName, fake);
const component = section(section(componentHeader, bridgeSection, header), compilerSection, core);
const extracted = await getMiriclAdapter(component);
assert.deepEqual(extracted.image, core);
assert.deepEqual(extractComponentCore(component, bridgeSection), header);
await assert.rejects(getMiriclAdapter(component.subarray(0, component.length - 1)), /section exceeds/u);
assert.throws(() => extractComponentCore(header, bridgeSection), /Wasm component/u);
assert.throws(() => extractComponentCore(componentHeader, bridgeSection), /Missing miricl\.repl-bridge/u);
assert.throws(() => extractComponentCore(section(component, bridgeSection, header), bridgeSection), /Duplicate miricl\.repl-bridge/u);
assert.throws(() => extractComponentCore(section(componentHeader, bridgeSection, componentHeader), bridgeSection), /core Wasm image/u);
assert.throws(() => extractComponentCore(Uint8Array.of(...component, 0, 1, 128, 0), bridgeSection), /Truncated image section length/u);
assert.throws(() => extractComponentCore(Uint8Array.of(...component, 0, 1, 1, 0), bridgeSection), /Truncated image custom section name/u);
assert.throws(() => extractComponentCore(Uint8Array.of(...component, 0, 128, 128, 128, 128, 16), bridgeSection), /exceeds u32/u);

if (process.argv[3]) {
  const terminal = new Uint8Array(await fs.readFile(process.argv[3]));
  await WebAssembly.compile(extractComponentCore(terminal, bridgeSection));
  const terminalImage = await getMiriclAdapter(terminal);
  assert.deepEqual(WebAssembly.Module.imports(await WebAssembly.compile(terminalImage.image)), [],
    'The terminal component carries an import-free compiler image for Node.');
}
console.log('Embedded image adapters load, compile, recover and retain saved state.');
