// Distribution images carry their matching JavaScript adapter, including the
// compiler-free image. The generic launcher executes it only when requested.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {gzipSync} from 'node:zlib';
import {loadMiricl, readMiriclFile, getMiriclAdapter, extractComponentCore} from '../../scripts/miricl-loader.mjs';
import {Miricl as SuppliedMiricl} from '../../scripts/miricl.mjs';
import {pollModule} from '../soundness-poll-imports.mjs';

const image = process.argv[2] ?? 'miricl.wasm';
const scripting = path.join(path.dirname(image), 'miricl-interpreter.wasm');
const sectionName = 'miricl.adapter.gz';
const compilerSection = 'miricl.node-compiler';
const bridgeSection = 'miricl.repl-bridge';
const coreImageVersion = 30;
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
const graphWire = (vm, bytes, count, streams) => {
  const roots = Object.keys(vm.vm).find(name => name.startsWith('core-roots:')).split(':')[1];
  // Root the first object so malformed fields reach graph and storage validation.
  const values = Array.from(roots, (_, slot) => slot === roots.indexOf('r') ? 2 : 0);
  return section(bytes, 'miricl.core', Uint8Array.from([coreImageVersion, ...values, ...word(count), ...streams]));
};
const graphImage = (vm, bytes, count, headers, columns) => {
  // Use small groups in reverse physical order to exercise group transitions
  // and ensure restoration follows logical ordinals even for empty columns.
  const logical = [headers, ...columns], wire = [];
  for (let i = 0; i < logical.length; i += 3) {
    const physical = logical.slice(i, i + 3).map((data, index) => ({data, index})).reverse();
    wire.push(...word(physical.length));
    for (const {data, index} of physical) wire.push(...word(4 * index), ...word(data.length));
    for (const {data} of physical) wire.push(...data);
  }
  return graphWire(vm, bytes, count, wire);
};
// Exercise the current image graph boundary independently of the outer Wasm
// validator. A runtime-owned layout supplies an immutable reference field.
async function checkStructReferences(vm, original) {
  const [indexType, slotsType, pagesType] = vm.vm['core-function-binding-layout']();
  const packedType = vm.vm['core-packed-type'].value;
  const type = Object.keys(vm.vm).map(name => name.split(':')).find(([kind, id, signature]) =>
    kind === 'core-read' && Number(id) !== indexType && Number(id) !== packedType &&
    signature?.includes('r') && !signature.includes('e'));
  assert.ok(type, 'The runtime exposes an immutable reference layout.');
  const reject = (count, headers, columns, error) =>
    assert.rejects(loadMiricl(graphImage(vm, original, count, headers, columns)), error);
  const bit = word(2 ** type[2].indexOf('r'));
  const immutable = [0, ...word(Number(type[1])), ...bit];
  // A first miss of +1 selects object 1. Discovery selects object 2.
  await reject(1, [...immutable, 0], [[3], [0, 2]], /Invalid immutable reference/u);
  await reject(1, [...immutable, ...bit], [[]], /Invalid object reference/u);
  // A hashless cons cannot expose private native bytes, even when its CAR
  // first refers back to the cons itself and the bad edge is its CDR.
  const pair = [0, ...word(vm.vm['core-cons-type'].value)];
  const native = [0, ...word(vm.vm['core-native-bytes-type'].value)];
  await reject(2, [...pair, 2, 2, ...native],
    [[], [1], [1], [0, 42]], /Invalid native code reference/u);
  await reject(2, [...pair, 6, 4, ...native],
    [[3], [0, 2], [], [1], [1], [0, 42]], /Invalid native code reference/u);
  const invalid = /Invalid discovery mask/u;
  const index = [0, ...word(indexType)], slots = [0, ...word(slotsType)];
  await reject(1, [...index, 0], [], /Truncated Miricl image/u);
  await reject(1, [...index, 1, 2], [], invalid); // absent field
  await reject(1, [...index, 3, 4], [], /Invalid object field mask/u);
  await reject(2, [...index, 1, 0, ...slots], [[1], [0]], invalid); // explicit discovery
  await reject(2, [...index, 1, 1, ...slots], [[1], [0]], /Unexpected data after Miricl image/u);
  await reject(2, [...index, 1, 0, ...slots], [[3], [0, 2], [0]], /Unreachable object/u);
  // The first field cannot refer forward to a child introduced by the second.
  await reject(2, [...index, 3, 2, ...slots], [[3], [0, 4], [], [0]], /undiscovered object reference/u);
  // Both fields of object 1 name object 2. Object 2 refers to itself and
  // discovers object 3. Opposite discovery masks share the same two tag
  // columns. Only after decoding both rows can typed storage reject object 1.
  await reject(3, [...index, 3, 1, ...index, 3, 2, 0, ...word(pagesType)],
    [[3], [3], [0, 4], [0, 4], [0]], /Invalid symbol index storage at object 1/u);

  // Packed storage must be a fresh blocks array before the typed constructor
  // runs. A missing slot, NIL, immediate zero and the owner itself are invalid.
  const packed = [0, ...word(packedType)], storage = /Invalid packed vector storage ownership/u;
  await reject(1, [...packed, 6, 0], [[4], [4]], storage);
  for (const edge of [[[0]], [[2], [0]], [[3], [0, 2]]])
    await reject(1, [...packed, 14, 0], [[4], [4], ...edge], storage);
  // Even an empty string or a bit vector must reject the wrong child layout.
  await reject(2, [...packed, 12, 8, ...slots], [[4], [], [0]], storage);
  for (const kind of [1, 2])
    await reject(2, [...packed, 14, 8, ...slots], [[4], [4 * kind], [], [0]], storage);
  // A single incoming edge from an ordinary array cannot own private blocks.
  await reject(2, [...slots, 0, ...word(vm.vm['core-blocks-type'].value)],
    [[1], [1], [0], [1], [0]], storage);

  // Character dimensions are unsigned. The blocks length column stays empty.
  const string = (dimension, columns, error) =>
    reject(2, [...packed, 14, 8, 0, ...word(vm.vm['core-blocks-type'].value)],
      [word(dimension), [4], [], ...columns], error);
  for (const dimension of [536870911, 0x80000000])
    await string(dimension, [[], [1], [0]], /Invalid packed vector dimension/u);
  await string(1, [[2], [4], [0, 65]], /Unexpected data after Miricl image/u);
  await string(5, [[], [4], [0, 65, 66, 67, 68]], /Truncated Miricl image/u);
  // The inferred size is valid but the first character code is #x110000.
  await string(1, [[], [0], [4, 0], [17]], /Invalid packed vector at object 1/u);
  checkBindings(vm);
}
const checkBindings = vm => assert.equal(vm.evaluate('(check-image-function-bindings)', {eof: true}).output, 'T\n');

async function rejectMalformedColumns(vm, original, module) {
  const [indexType, slotsType, pagesType] = vm.vm['core-function-binding-layout']();
  const wideType = vm.vm['core-blocks-type'].value;
  const array = (type, columns) => graphImage(vm, original, 1, [0, ...word(type)], columns);
  await assert.rejects(loadMiricl(array(slotsType, [[17], []])), /Invalid array length/u);
  await assert.rejects(loadMiricl(array(slotsType, [[2], [0], []])), /Truncated Miricl image/u);
  // Two discoveries exceed the graph. The intervening NIL and immediate
  // consume slots without discovering objects.
  await assert.rejects(loadMiricl(graphImage(vm, original, 2, [0, ...word(slotsType), 1],
    [[4, 0], [1], [0], [2], [0], [1]])), /Invalid object reference/u);
  // A reference to the directory itself is in range but has the wrong type.
  await assert.rejects(loadMiricl(array(pagesType, [[1], [3], [0, 2]])), /Invalid symbol index page/u);
  await assert.rejects(loadMiricl(array(slotsType, [[1], [3], [0, 128]])), /Truncated Miricl image/u);
  await assert.rejects(loadMiricl(array(slotsType, [[1], [2], word(0x80000000)])), /Invalid immediate/u);
  await assert.rejects(loadMiricl(array(slotsType, [[1], [3], [0, ...word(0x7ffffffe)]])), /Invalid object reference delta/u);
  // From the initial zero base, +2 selects an undiscovered target.
  await assert.rejects(loadMiricl(array(slotsType, [[1], [3], [0, 4]])), /undiscovered object reference/u);
  await assert.rejects(loadMiricl(array(slotsType, [[1], [4], [0]])), /Missing or undiscovered object reference/u);
  // The miss stores owner 1 in slot 1. Slot 0 remains empty inside the allocated range.
  const sharedTags = (first, second) => [first, second, ...Array(15).fill(0)];
  await assert.rejects(loadMiricl(array(slotsType, [[17], sharedTags(3, 4), [0, 2]])), /Missing or undiscovered object reference/u);
  await assert.rejects(loadMiricl(array(slotsType, [[17], sharedTags(3, 3), [0, 2, 0]])), /Duplicate reference cache miss/u);
  // Slot 1 is populated in the first position's cache alone.
  await assert.rejects(loadMiricl(array(slotsType, [[2], [3], [0, 2], [5], [0]])), /Missing or undiscovered object reference/u);
  // Two struct fields discover separate arrays of the same layout. A miss
  // in the first array visited cannot populate a cache slot in the other.
  await assert.rejects(loadMiricl(graphImage(vm, original, 3,
    [0, ...word(indexType), 3, 3, 0, ...word(slotsType), 2],
    [[], [], [1, 1], [3], [0, 2], [5], [0]])), /Missing or undiscovered object reference/u);
  await assert.rejects(loadMiricl(array(slotsType, [[0], [1]])), /Unexpected data after Miricl image/u);
  await assert.rejects(loadMiricl(array(wideType, [[1], [0]])), /Invalid array length/u);
  // Both words use the high-byte plane. The second word still needs its own byte.
  await assert.rejects(loadMiricl(array(wideType, [[2], [0], [129, 128], [31], [42]])), /Truncated Miricl image/u);
  // The first mask opens two planes. Its low-byte plane must end after one byte.
  await assert.rejects(loadMiricl(array(wideType, [[2], [0], [129, 0], [31, 32], [42]])), /Unexpected data after Miricl image/u);
  await assert.rejects(loadMiricl(array(wideType, [[0], [2]])), /Invalid wide array encoding/u);
  await assert.rejects(loadMiricl(array(wideType, [[2], [5]])), /Invalid wide array encoding/u);
  for (const [length, mode] of [[0, 130], [24, 133], [2, 249], [2, 255]])
    await assert.rejects(loadMiricl(array(wideType, [[length], [mode]])), /Invalid wide array encoding/u);
  await assert.rejects(loadMiricl(array(wideType, [[2], [2], [0, 65, 66]])), /Truncated Miricl image/u);
  await assert.rejects(loadMiricl(array(wideType, [[2], [4], [0, 65, 66]])), /Unexpected data after Miricl image/u);
  // Both lengths in the same class use one opaque byte frame.
  await assert.rejects(loadMiricl(array(wideType, [[2], [1], [128, 0, 65, 66, 67, 68]])), /Noncanonical byte frame word/u);
  await assert.rejects(loadMiricl(array(wideType, [[2], [1], [1, 0]])), /Invalid byte array compression/u);
  await assert.rejects(loadMiricl(array(wideType, [[24], [1], [0, ...Array(47).fill(65)]])), /Truncated Miricl image/u);
  await assert.rejects(loadMiricl(array(wideType, [[24], [2], [0, ...Array(48).fill(65)]])), /Unexpected data after Miricl image/u);
  await assert.rejects(loadMiricl(array(wideType, [[24], [5]])), /Invalid wide array encoding/u);
  // Wide arrays under a common parent reuse their descriptor's history.
  const wideChildren = (lengths, modes, suffixes) => graphImage(vm, original, 1 + lengths.length,
    [0, ...word(slotsType), 0, ...word(wideType), ...lengths.slice(1).map(() => 2)],
    [[lengths.length], ...lengths.map(() => [1]), lengths, modes, [0, ...suffixes]]);
  // Prefixes must fit both short arrays in the selected byte column.
  // Empty short arrays reset only their history. Long arrays never supply it.
  for (const [lengths, modes, suffixes] of [
    [[2, 2], [1, 133], [11, 12, 13, 14]],
    [[2, 2], [129, 5], [255, 12, 13, 14]],
    [[2, 4], [1, 21], [11, 12, 13, 14]],
    [[4, 2], [1, 21], [11, 12, 13, 14, 15, 16, 17, 18]],
    [[2, 0, 2], [1, 1, 5], [11, 12, 13, 14]],
    [[2, 24, 4], [1, 1, 21], [11, 12, 13, 14, ...Array(48).fill(65)]],
  ]) await assert.rejects(loadMiricl(wideChildren(lengths, modes, suffixes)), /Invalid wide array encoding/u);
  // A named array opens both the literal frame and a separate word column.
  for (const [ids, error] of [
    [[], /Truncated Miricl image/u],
    [[128], /Truncated Miricl image/u],
    [[128, 0], /Noncanonical bootstrap name word/u],
    [word(0xffffffff), /Invalid bootstrap name reference/u],
  ]) await assert.rejects(loadMiricl(array(wideType, [[2], [245], [0], ids])), error);
  await assert.rejects(loadMiricl(array(wideType, [[24], [245]])), /Invalid wide array encoding/u);
  // Read the first preset's length before initialization drops the name
  // table. Even an all-named graph must consume both columns exactly.
  const fresh = new WebAssembly.Instance(module).exports;
  assert.ok(fresh['core-preset:0'](1));
  const size = new Uint8Array(fresh.memory.buffer)[2];
  const length = 2 * Math.ceil(size / 4), mode = 245 + 2 * length - size;
  for (const [data, ids] of [[[0, 65], [0]], [[0], [0, 0]]])
    await assert.rejects(loadMiricl(array(wideType, [[length], [mode], data, ids])), /Unexpected data after Miricl image/u);
  // Change the padding without pushing a short array into the long form.
  const wrongMode = mode === 245 ? 246 : mode - 1;
  await assert.rejects(loadMiricl(array(wideType, [[length], [wrongMode], [0], [0]])), /Invalid bootstrap name reference/u);
  await assert.rejects(loadMiricl(array(wideType, [[2], [1], [0, 65, 66, 67, 68], [0]])), /Unexpected data after Miricl image/u);
  // Different scalar prefixes have separate byte columns but share the
  // previous high word. The first prefix establishes the largest valid one.
  const scalar = Object.keys(vm.vm).map(name => name.split(':')).find(([kind, , signature]) =>
    kind === 'core-read' && signature?.[0]?.toLowerCase() === 'i' && !signature.includes('e'));
  assert.ok(scalar);
  const scalarField = [0, ...word(Number(scalar[1])), 1];
  await assert.rejects(loadMiricl(graphImage(vm, original, 1, [...scalarField, 1, 1], [[0]])),
    /Invalid discovery mask/u);
  const scalarHeader = [...scalarField, 0];
  await assert.rejects(loadMiricl(graphImage(vm, original, 3,
    [0, ...word(slotsType), ...scalarHeader, 1, ...scalarHeader, 2],
    [[2], [1], [1], word(0x3fffffe), [2]])), /Invalid scalar field/u);
  // An initial difference of -1 gives a negative high word.
  await assert.rejects(loadMiricl(graphImage(vm, original, 1, [...scalarHeader, 1], [[1]])), /Invalid scalar field/u);
  // All three objects use the same scalar descriptor. The first stream
  // reaches highs 1, 0x1ffffff, then predicts one beyond the maximum.
  // The second reaches highs 2, 1, then predicts zero and subtracts one.
  const headers = [0, ...word(slotsType), ...scalarHeader, 1, 2, 2];
  for (const residuals of [[2, ...word(2 * (0x1ffffff - 2)), 0], [4, 5, 1]]) {
    await assert.rejects(loadMiricl(graphImage(vm, original, 4, headers,
      [[3], [1], [1], [1], residuals])), /Invalid scalar field/u);
  }
  checkBindings(vm);
}

async function checkReferenceRows(vm, original) {
  const [, slotsType, pagesType] = vm.vm['core-function-binding-layout']();
  const length = 17;
  const first = Array(length).fill(0);
  const rows = (...columns) => graphImage(vm, original, 3,
    [0, ...word(slotsType), 0, ...word(pagesType), 2],
    [[2], [1], [1], [length, length], ...columns]);
  const reject = (columns, error) => assert.rejects(loadMiricl(rows(...columns)), error);
  await reject([first, [2]], /Invalid reference row mode/u);
  await reject([first, [1, 0, 0]], /Truncated Miricl image/u);
  await reject([first, [1, 0, 0, 2]], /Invalid reference row padding/u);
  await reject([first, [1, 3, 0, 0]], /Invalid reference row change count/u);
  await reject([first, [1, 1, 0, 0], []], /Invalid array length/u);
  await reject([first, [1, 1, 0, 0], [1]], /Invalid object reference/u);
  await reject([first, [1, 0, 0, 0, 0]], /Unexpected data after Miricl image/u);
  // The root discovers a parent (ID 2) and a row (ID 3). Visiting the
  // parent introduces row 4, whose self-edge is copied when row 3 is
  // visited. Validation in ID order must find the copied edge first.
  await assert.rejects(loadMiricl(graphImage(vm, original, 4,
    [0, ...word(slotsType), 1, 0, ...word(pagesType), 2],
    [[2, 1], [1, 1], [1], [length, length], [3, ...first.slice(1)], [0, 8], [1, 0, 0, 0]])),
    /Invalid symbol index page 0 at object 3/u);
  checkBindings(vm);
}

async function checkReferenceDictionaries(vm, original) {
  const [, , pagesType] = vm.vm['core-function-binding-layout']();
  // Every child is an empty page directory. Valid reference streams reach
  // typed page validation, which rejects a directory used as one of its pages.
  const check = (count, tags, delta, error, side = []) => {
    const headers = [0, ...word(pagesType), ...Array(count - 1).fill(1)];
    const lengths = [...word(tags.length), ...Array(count - 1).fill(0)];
    return assert.rejects(loadMiricl(graphImage(vm, original, count, headers, [lengths, [...tags, ...side], delta])), error);
  };
  const pageError = /Invalid symbol index page/u;
  const lengthError = /Invalid .*dictionary length/u, entryError = /Invalid .*dictionary entry/u;
  const rankError = /Invalid .*reference rank/u, undiscovered = /undiscovered object reference/u;
  const trailing = /Unexpected data after Miricl image/u;
  await check(1, [4], [2, 1, 1], lengthError);
  await check(2, [4], [2, 1], lengthError);
  await check(4097, [4], [...word(4097), ...Array(4097).fill(1)], lengthError);
  await check(1, [4], [1, 0, 0], entryError);
  await check(1, [4], [1, 2, 0], entryError);
  await check(2, [4], [1, 2, 0], undiscovered);
  await check(1, [5], [1, 1, 0], rankError);
  await check(1, [3], [1, 1, 0, 2], /Duplicate reference dictionary miss/u);
  // The suffix cannot overlap a consumed tag, even when it fits the entire column.
  const sideError = /Invalid reference rank payload length/u;
  await check(1, [4], [1, 1, 1], sideError);
  await check(1, [4], [1, 1, ...word(0xffffffff)], sideError);
  await check(1, [4], [1, 1, 1], trailing, [0]);
  await check(1, [4], [1, 1, 0, 0], trailing);
  await check(1, [4], [1, 1, 0], pageError);

  // A dictionary hit between misses leaves the miss predictor at ID 1.
  // Incorrectly updating it to the hit (ID 2) selects undiscovered ID 4.
  const padding = Array(17).fill(0);
  await check(3, [1, 1, 3, 4, 3, ...padding], [1, 2, 0, 2, 4], pageError);
  // A direct-cache hit for ID 1 must likewise preserve the last miss (ID 2).
  await check(3, [1, 1, 3, 3, 5, 3, ...padding], [0, 2, 2, 2], pageError);

  // Direct ranks identify IDs 3..238. The two populated rank banks hold
  // IDs 1, 2 and 239..494. Cross the bank boundary in both directions.
  const n = 494, direct = [3, ...Array(235).fill(1)];
  const table = [...word(n), ...direct, 1, 1, ...word(237), ...Array(255).fill(1)];
  const edges = Array(n - 1).fill(1);
  const ranked = (tags, side, error) => check(n, [...edges, ...tags], [...table, ...word(side.length)], error, side);
  await ranked([239, 240, 241, 4, 240], [255, 0, 0], pageError);
  await ranked([241], [2], rankError);
  await ranked([255], [255], rankError);
  await ranked([240], [], /Truncated Miricl image/u);
  await ranked([240], [0, 0], trailing);
  // A suffix cannot supply missing tags, nor can unused tags supply low bytes.
  await check(n, [...edges, 240, 0], [...table, 1], /Truncated Miricl image/u);
  await check(n, [...edges, 240], [...table, 0], /Truncated Miricl image/u, [0]);
  await check(n, [...edges, 4], [...word(n), ...direct, 3, ...Array(n - direct.length - 1).fill(1), 0], entryError);
  await check(n, [...edges, 3], [...table, 0, 2], /Duplicate reference dictionary miss/u);
  await check(n, [241, ...edges], [...table, 1], undiscovered, [0]);
  checkBindings(vm);
}

async function rejectMalformedDirectories(vm, original) {
  const reject = (wire, error) => assert.rejects(loadMiricl(graphWire(vm, original, 1, wire)), error);
  await reject([0], /Invalid column count/u);
  await reject([...word(1025), ...Array(2 * 1025).fill(0)], /Invalid column count/u);
  await reject([2, 0, 0], /Invalid column count/u);
  await reject([2, 0, 0, 1, 0], /Invalid column index/u);
  await reject([1, 4, 0], /Invalid column index/u);
  await reject([2, 0, 2, 4, 1, 0, 0], /Truncated Miricl image/u);
  const encoded = (kind, frame) => [2, kind, frame.length, 4, 16, ...frame, ...Array(16).fill(5)];
  const sizeError = /Invalid sparse column size/u, gapError = /Invalid sparse column exception/u;
  for (const [frame, error] of [
    [[...word(0xffffffff), 0], sizeError], [[2, 0], sizeError],
    [[12, 0, 0, 1], gapError], [[12, 0, 1, 3, 0, 4], gapError],
    [[12, 0, 13, 1], gapError], [[12, 0, 2, 0], gapError],
    [[12, 0, 128], /Truncated Miricl image/u], [[12, 0, 1], /Truncated Miricl image/u],
    [[12, 0, 129, 0, 1], /Noncanonical column word/u],
  ]) await reject(encoded(1, frame), error);
  const digits = (a, b, c, ...payload) => [a, 0, 0, 0, b, 0, 0, 0, c, 0, 0, 0, ...payload];
  for (const frame of [
    [], digits(255, 0, 0, 1), digits(1, 1, 0, 1, 2), // short header, oversized lane, unused lane
    digits(1, 0, 0, 128), digits(1, 1, 0, 128, 0), // unterminated or redundant digit
    digits(1, 1, 1, 128, 128, 128, 128, 16), // outside u32
  ]) await reject(encoded(2, frame), /Invalid digit lanes/u);
  for (const frame of [
    [], [0, 0, 0, 0], [255, 255, 255, 255, 0], [8, 0, 0, 0, 0, 0, 1, 2], // truncated, excessive or zero expansion
    [17, 0, 0, 0, 0, 0, 0, 2, 1], // set bit past the last position
    [16, 0, 0, 0, 0, 1, 0], [16, 0, 0, 0, 0, 0, 0, 1], [16, 0, 0, 0, 0, 1, 0, 0],
  ]) await reject(encoded(3, frame), /Invalid column bitmap/u);
  // A zero bitmap size introduces an unfiltered byte packet. One literal
  // followed by a distance-one copy fills the column with 255. At the group
  // limit decoding succeeds and the header reader rejects the invalid ULEB.
  const repeated = size => [0, 0, 0, 0, size, 1, 255, 1,
    ...(size < 48 ? [1 + (size - 17) * 8, 1, 0] : [249, 2, size - 48, 0]), 1, 2, 0, 0, 0, 0];
  const limit = 2 * repeated(48).length + 16;
  await reject(encoded(3, repeated(limit)), /Invalid integer in Miricl image/u);
  for (const frame of [[0, 0, 0, 0, 0], [0, 0, 0, 0, 1], repeated(17), repeated(limit + 1)])
    await reject(encoded(3, frame), /Invalid byte array compression/u);
  const [, type] = vm.vm['core-function-binding-layout']();
  // Both claims fit separately against the six physical bytes. Opening the
  // array length column consumes the credit remaining after the header.
  await reject([2, 1, 4, 5, 2, 6, 0, 2, type, 7, 0], sizeError);
  // The bitmap shares its expansion budget with the preceding sparse header.
  await reject([2, 1, 4, 7, 7, 14, 0, 2, type, 16, 0, 0, 0, 0, 0, 0], /Invalid column bitmap/u);
  const header = [0, ...word(type)];
  const valid = [2, 4, 1, 0, ...word(header.length), 0, ...header];
  // An unused empty column inside the final group or following it is trailing data.
  await reject([3, 8, 0, ...valid.slice(1)], /Unexpected data after Miricl image/u);
  await reject([...valid, 1, 0, 0], /Unexpected data after Miricl image/u);
  checkBindings(vm);
}

async function checkBytePackets(vm, original) {
  const layouts = Object.keys(vm.vm).map(name => name.split(':'));
  const nativeBytesType = vm.vm['core-native-bytes-type'].value;
  const wordType = vm.vm['core-digits-type'].value;
  const [, nativeType, signature] = layouts.find(([kind, , signature]) =>
    kind === 'core-read' && signature?.includes('reiR'));
  const packet = (size, literals, tokens, extras, first, ...higher) => {
    const planes = Array.from({length: 4}, (_, i) => higher[i] ?? []);
    return [...word(size), ...[literals, tokens, extras, first, ...planes].flatMap(data => [...word(data.length), ...data])];
  };
  const array = (size, frame, mode = 1) => graphImage(vm, original, 1, [0, ...word(wordType)],
    [word(size), [mode], frame]);
  const invalid = /Invalid byte array compression|Truncated Miricl image/u;
  // Two literals keep a minimum match within the fourfold expansion bound.
  const pair = [33, 34], long = Array(16).fill(33);
  for (const frame of [
    [18, 2, 33, 34, 2, 2], // truncated subcolumn
    packet(18, pair, [2], [0], [1]), // negative initial distance
    packet(18, pair, [2], [0], [0]), // zero initial distance
    packet(18, pair, [2], [0], [6]), // before beginning of output
    packet(48, long, [7, 0], [9, 0], [2, 31]), // 1 - 16 is negative
    packet(48, long, [7, 0], [9, 0], [32, 31]), // 16 - 16 is zero
    packet(18, pair, [2], [0], ...word(0xffffffff).map(byte => [byte])), // maximum absolute code
    packet(18, pair, [10], [0], [2]), // match exceeds remaining output
    packet(5597, Array(1500).fill(33), [255], [...word(1500 - 7), ...word(4097 - 16 - 31), 0], [2]),
    packet(18, pair, [3], [0], [2]), // literal run exceeds input
    packet(32, long, [7], [], [2]), // missing long literal count
    packet(63, long, [255], [9], [2]), // missing long match count
    packet(63, long, [255], [9, 128], [2]), // truncated match count
    packet(63, long, [255], [9, ...word(0xffffffff), 0], [2]), // overflow on adding the minimum
    packet(20, [33, 34, 35, 36], [4], [], [2]), // missing final literal run
    packet(18, pair, [2], [0, 0], [2]), // unused extra
    packet(18, pair, [2, 0], [0], [2]), // unused token
    packet(18, pair, [2], [0], [2], [1]), // unused higher plane
    packet(18, pair, [2], [0], [130]), // missing second plane byte
    packet(18, pair, [2], [0], [130], [128], [128], [128]), // missing fifth byte
    packet(18, pair, [2], [0], [130], [128], [128], [128], [16]), // exceeds u32
    packet(18, pair, [2], [0], [130], [0]), // redundant continuation
    packet(18, [33, 34, 35], [2], [0], [2]), // unused literal
    packet(19, pair, [2], [0], [2]), // incomplete output
    packet(0xffffffff, pair, [2], [0], [2]), // expansion limit
    [...packet(18, pair, [2], [0], [2]), 0], // trailing frame data
  ]) await assert.rejects(loadMiricl(array(18, frame)), invalid);
  await assert.rejects(loadMiricl(array(2, [0, 33])), /Truncated Miricl image/u);
  await assert.rejects(loadMiricl(array(1024 * 1024 + 1, [0, 33])), /Truncated Miricl image/u);
  await assert.rejects(loadMiricl(array(1, [0, 33, 34])), /Unexpected data after Miricl image/u);
  await assert.rejects(loadMiricl(array(1, [0, 1, 2, 3], 2)), /Truncated Miricl image/u);
  await assert.rejects(loadMiricl(array(1, [0, 1, 2, 3, 4, 5], 2)), /Unexpected data after Miricl image/u);
  await assert.rejects(loadMiricl(array(1, [0], 3)), /Invalid array encoding/u);

  // Include a maximum-length overlapping copy in a custom section. The type
  // section alternates a two-byte absolute distance with distance one.
  const pad = 1500, max = 4096, parameters = 4 * 16;
  // The distant bytes alternate between valid parameter types and zeros.
  // Taking the far distance on the second copy selects invalid zero bytes.
  const lookup = Array.from({length: 128}, (_, i) => (i & 16) ? 0 : 0x7f);
  const prefix = [...header, 0, ...word(1 + pad + max + lookup.length), 0, ...Array(pad).fill(0)];
  const type = [1, 0x60, ...word(parameters)];
  const middle = [...lookup, 1, ...word(type.length + parameters + 1), ...type];
  const bytes = [...prefix, ...Array(max).fill(0), ...middle, ...Array(64).fill(0x7f), 0];
  const codeBit = 2 ** (signature.indexOf('e') - 1);
  const nativeHeader = [0, ...word(Number(nativeType)), ...word(7 * codeBit), ...word(codeBit)];
  const native = (mode, frame, size = bytes.length, codeSize = size, type = nativeBytesType) =>
    graphImage(vm, original, 2, [...nativeHeader, 0, ...word(type)],
      [[], [0], word(codeSize * 4), word(size), [mode], frame]);
  // The graph requests entry zero, which is the imported poll token.
  // Neither aliases nor promotion may turn an invalid original into a
  // usable module. The second fixture writes to an immutable global.
  const poll = pollModule(), invalidWrite = pollModule({mutable: true});
  assert.ok(WebAssembly.validate(poll));
  assert.equal(WebAssembly.validate(invalidWrite), false);
  await assert.rejects(loadMiricl(native(1, [0, ...poll], poll.length)), /re-export of poll state or token/u);
  await assert.rejects(loadMiricl(native(1, [0, ...invalidWrite], invalidWrite.length)), WebAssembly.CompileError);

  // Function 1 returns the private entry at index 0. An export added
  // during restoration could accidentally declare its invalid REF.FUNC.
  const privateEntry = (exports, declaration = []) => Uint8Array.from([
    ...header, 1, 11, 2, 0x60, 2, 0x6f, 0x6f, 1, 0x6f, 0x60, 0, 1, 0x70,
    3, 3, 2, 0, 1, 7, exports.length, ...exports, ...declaration,
    10, 11, 2, 4, 0, 0xd0, 0x6f, 11, 4, 0, 0xd2, 0, 11,
  ]);
  const undeclared = privateEntry([0]);
  assert.equal(WebAssembly.validate(undeclared), false);
  assert.ok(WebAssembly.validate(privateEntry([1, 2, 95, 48, 0, 0])));
  await assert.rejects(loadMiricl(native(1, [0, ...undeclared], undeclared.length)), WebAssembly.CompileError);

  // Declare the entry in an element segment and give the getter the
  // competing name "_0". Only the private function is saved.
  const declared = privateEntry([1, 2, 95, 48, 0, 1], [9, 5, 1, 3, 0, 1, 0]);
  const entry = new WebAssembly.Instance(new WebAssembly.Module(declared)).exports._0();
  const stored = vm.vm[`core-new:${nativeBytesType}`](declared.length);
  declared.forEach((value, i) => vm.vm[`core-set:${nativeBytesType}`](stored, i, value));
  const box = fixtureValue(vm, '*embedded-image-bytes*');
  vm.vm[`core-set:${vm.vm['core-object-type'](box)}`](box, 0,
    vm.vm['core-native-function'](entry, null, null, declared.length, stored));
  const far = word(middle.length + 32);
  const compressed = source => packet(bytes.length, [...prefix, ...source, 0],
    [255, 7, 0, 0, 0], [...word(prefix.length - 7), ...word(max - 16 - 31), ...word(middle.length - 7), 1],
    [2, far[0], 33, far[0], 33], [far[1], far[1]]);
  // The missing export is diagnosed only after decoding the overlapping copies
  // and validating the reconstructed Wasm, including every parameter type.
  for (const frame of [[0, ...bytes], compressed(middle)])
    await assert.rejects(loadMiricl(native(1, frame)), /no export section/u);
  // The third parameter copy now starts with an invalid Wasm type.
  const badType = middle.slice();
  badType[32] = 0;
  await assert.rejects(loadMiricl(native(1, compressed(badType))), WebAssembly.CompileError);
  // The six parameter copies read from offsets 0, 0, 32, 31, 64 and 80.
  // Changes of +16 and -16 use deltas, +17 and -17 use absolute distances,
  // and a zero delta repeats the previous distance.
  const table = Array(lookup.length).fill(0);
  for (const offset of [0, 32, 31, 64, 80]) table.fill(0x7f, offset, offset + 16);
  const source = [...prefix, ...Array(max).fill(0), ...table, 1, 100, 1, 0x60, 96];
  const farther = word(middle.length + 17 + 32);
  const changing = () => native(1, packet(source.length + 97, [...source, 0],
    [7, 0, 0, 0, 0, 0], [...word(source.length - 7), 1],
    [far[0], 32, 31, farther[0], far[0], 0], [far[1], farther[1], far[1]]), source.length + 97);
  await assert.rejects(loadMiricl(changing()), /no export section/u);
  source[prefix.length + max + 95] = 0;
  await assert.rejects(loadMiricl(changing()), WebAssembly.CompileError);
  const fixedWords = bytes.flatMap(byte => [byte, 0, 0, 0]);
  await assert.rejects(loadMiricl(native(2, [0, ...fixedWords])), /Native code must use packed byte storage/u);
  await assert.rejects(loadMiricl(native(0, [0])), /Native code must use packed byte storage/u);
  await assert.rejects(loadMiricl(native(1, [0, ...bytes], bytes.length, bytes.length - 1)), /Invalid native code size/u);
  await assert.rejects(loadMiricl(native(1, [0, ...bytes], bytes.length, bytes.length, wordType)),
    /Invalid native code reference/u);
  const [, slotsType] = vm.vm['core-function-binding-layout']();
  await assert.rejects(loadMiricl(graphImage(vm, original, 2,
    [0, ...word(slotsType), 0, ...word(nativeBytesType)], [[1], [1], [1], [1], [0, 42]])),
    /Invalid native code reference/u);

  const framedLanes = (...lanes) => lanes.flatMap(lane => [...word(lane.length), ...lane]);
  const framedOperands = (...lanes) => framedLanes(...lanes, ...Array(11 - lanes.length).fill([]));
  const filtered = (data, marker = 1) => [marker, ...packet(data.length, data, [], word(data.length), [])];
  // Marker bytes occur as type arities, arbitrary data and operand bytes.
  // A fourth high byte starts a new marker position. The final operand
  // ends at EOF with its continuation bit set.
  const arities = [16, 18, 65, 32, 33, 34];
  const types = arities.flatMap(n => [0x60, n, ...Array(n - 1).fill(127), 0]);
  const sectionSize = types.length + arities.length + 1;
  // Both 7 and 8 follow the raw bytes 32, 0, 65. In the second
  // occurrence 32 is itself an operand and absent from the main lane.
  const plain = [...header, 1, ...word(sectionSize), arities.length, ...types,
    0, 22, 0, 32, 65, 65, 0, 65, 65, 32, 16, 255, 34];
  const call = [127, 127, 128], constant = [127, 32, 16], local = [127, 127, 127, 65, 128];
  const nativeFilter = localBytes => {
    const lanes = [plain, call, constant, localBytes, [], [129, 130], [], [255], [], [0], [7, 8]];
    const data = framedOperands(...lanes);
    // Repeat the first 127 in the main lane with a minimum-length filtered
    // copy. The first parameter of the type itself comes from the call lane.
    const start = word(plain.length).length + plain.indexOf(127) + 1;
    const literals = [...data.slice(0, start), ...data.slice(start + 12)];
    const extras = [...word(start - 7), ...word(literals.length - start)];
    return native(1, [1, ...packet(data.length, literals, [7], extras, [2])],
      lanes.reduce((sum, lane) => sum + lane.length, 0));
  };
  await assert.rejects(loadMiricl(nativeFilter(local)), /no export section/u);
  await assert.rejects(loadMiricl(nativeFilter([0, ...local.slice(1)])), WebAssembly.CompileError);

  // Use marker bytes as custom section sizes. For short sections the
  // operand is a padded name length. For 0xd2 it completes the section
  // size itself. The 0xff padding makes a short reconstruction invalid.
  const named = size => [0, size, ...Array(size - 2).fill(97)];
  const padded = size => [0, 0xd2, 0, ...Array(size - 1).fill(255)];
  // Each family has a distinct first digit followed by zero. The next
  // name lengths step down to one, wrapping modulo 128. The intervening
  // three-digit operand has second byte 128 and its own history.
  const main = [...header, ...named(16), ...named(65), ...named(32), ...padded(338),
    ...padded(210), ...named(18), ...named(65), ...named(34), ...padded(210)];
  for (const tail of [[], [42], [255], [255, 255]]) {
    const lanes = [[...main, 0, 2 + tail.length, 0, 0xd2], [131, 254], [132, 253], [133, 252],
      [130, 129, 255, ...tail.slice(0, 1)], [0, 0], [0, 0], [0, 0], [0, 128, 0, 0, ...tail.slice(1)]];
    const size = lanes.reduce((sum, lane) => sum + lane.length, 0);
    await assert.rejects(loadMiricl(native(1, filtered(framedOperands(...lanes)), size)), /no export section/u);
  }

  // Frame words must be minimal, even around a byte-exact Wasm payload.
  const lane = framedOperands([11]), extents = [1, ...Array(63).fill(0)];
  const directory = framedLanes([0], [1, 1]);
  const single = filtered([...directory, ...extents, ...lane], 2);
  const padWord = (bytes, at = 0) => [...bytes.slice(0, at), bytes[at] | 128, 0, ...bytes.slice(at + 1)];
  for (const frame of [
    padWord(single, 1), padWord(single, 2), // filtered size and literal column length
    filtered([...padWord(directory), ...extents, ...lane], 2),
    filtered([...framedLanes([128, 0], [1, 1]), ...extents, ...lane], 2),
    filtered([...directory, ...extents, ...padWord(lane)], 2),
    packet(3, [1, 1, 11], [], [131, 0], []), // final literal count
  ]) await assert.rejects(loadMiricl(array(3, frame)), /Noncanonical byte frame word/u);
  await assert.rejects(loadMiricl(array(3, filtered([...directory, ...padWord(extents), ...lane], 2))),
    /Noncanonical native body extent word/u);

  // The 65-, 64- and 4-byte groups appear in reverse order. Within the
  // 4-byte group the nullary constant must precede the unary identity.
  // Reversing them puts local.get 0 in a function with no locals.
  // Preserve the padded count and first length and trailing custom section.
  const before = [...header, 1, 10, 2, 96, 0, 1, 127, 96, 1, 127, 1, 127,
    3, 5, 4, 0, 0, 0, 1, 10, ...word(144)];
  const metadata = [...before, 132, 0, 193, 0, 64, 4, 4, 0, 1, 0];
  const bodies = target => framedOperands(
    [0, 65, 11, 0, 32, 11, 0, ...Array(60).fill(1), 16, 11, 0, ...Array(61).fill(1), 65, 11],
    [target], [41, 42], [0]);
  const grouped = (map, meta, extents, lanes) => filtered([...framedLanes(map, meta),
    ...Array.from({length: 64}, (_, i) => extents[i + 1] ?? 0).flatMap(word), ...lanes], 2);
  const moduleImage = target => native(1, grouped([before.length], metadata, {4: 8, 64: 64}, bodies(target)),
    metadata.length + 65 + 64 + 8);
  await assert.rejects(loadMiricl(moduleImage(0)), /no export section/u);
  await assert.rejects(loadMiricl(moduleImage(4)), WebAssembly.CompileError);
  for (const [map, meta, code, extents = {1: code.length}] of [
    [[], [1], []], // no code sections
    [[3], [1, 1], [11]], // literal gap exceeds metadata
    [[0], [0], []], // empty section
    [[0], [1, 0], []], // empty body
    [[0], [1, 128], [11]], // truncated length
    [[0], word(0xffffffff), [11]], // impossible function count
    [[0], [1, 2], [11], {2: 1}], // body overrun
    [[0], [1, 2], [11, 11]], // correct short byte total in the wrong length group
    [[0], [1, 1], [11, 11]], // unclaimed short bytes
    [[0], [1, 1], [11, 11], {1: 1}], // unclaimed long bytes
    [[0], [1, 1], [11], {1: 2}], // extent exceeds the entire body stream
    [[0], [1, 1], [11], {}], // short body in the long partition
    [[0], [1, 65], Array(65).fill(11), {1: 1}], // long body one byte short
  ]) {
    const frame = grouped(map, meta, extents, framedOperands(code));
    await assert.rejects(loadMiricl(array(meta.length + code.length, frame)), invalid);
  }

  const filterError = /Invalid .*byte|Truncated Miricl image/u;
  for (const frame of [
    [1, 0], [1, 1], // no raw or nested filtered inner frame
    [1, ...packet(0xffffffff, [], [], [0], [])], // inner expansion limit
    filtered([...word(0xffffffff), ...Array(10).fill(0)]), // lane exceeds inner payload
    filtered([...framedOperands([16]), 0]), // trailing data
    filtered(framedOperands([65, 0], [9])), // operand in the wrong lane
    filtered(framedOperands([16], [1, 2])), // unused operand after terminator
    filtered(framedOperands([18], [128], [], [], [], [], [1])), // return_call continuation in constant lane
    filtered(framedOperands([65], [], [128], [], [], [], [128], [1])), // missing third constant byte
    filtered(framedOperands([0xd2, 0], [], [], [], [255])), // missing second byte before EOF
    filtered(framedOperands([32, 65], [], [], [1])), // local digit in ordinary lane
    filtered(framedOperands([32, 65], [], [1], [], [], [], [], [], [], [0])), // constant in ordinary lane
    filtered(framedOperands([32, 65], [], [], [], [], [], [], [128], [], [128])), // missing third local byte
  ]) await assert.rejects(loadMiricl(array(3, frame)), filterError);
  checkBindings(vm);
}

async function rejectMalformedFunctionIndexes(vm, original) {
  const core = vm.vm;
  const [indexType, slotsType, pagesType, ordinary, setter] =
    core['core-function-binding-layout']();
  // A non-NIL immediate is not typed index storage or a typed directory page.
  await assert.rejects(loadMiricl(graphImage(vm, original, 1, [0, ...word(indexType), 3, 0], [[2], [0], [2], [0]])),
    /Invalid symbol index storage/u);
  const readRoots = core[Object.keys(core).find(name => name.startsWith('core-roots:'))];
  const readIndex = core[Object.keys(core).find(name => name.startsWith(`core-read:${indexType}:`))];
  const arrayLength = (type, object) => core[`core-array:${type}:r`](object);
  const roots = readRoots();
  const [dense, pages] = readIndex(roots[setter]);
  for (const type of new Set([pagesType, core['core-object-type'](pages)])) {
    await assert.rejects(loadMiricl(graphImage(vm, original, 1, [0, ...word(type)], [[1], [2], [0]])),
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
  const rejectRoot = (index, invalid) => {
    const incoming = roots.slice();
    incoming[index] = invalid;
    assert.equal(core['core-set-roots'](...incoming), index + 1);
    assert.equal(readRoots()[index], roots[index]);
    checkBindings(vm);
  };
  // Symbol banks must be complete before restored library code can use them.
  for (const index of core['core-slot-symbol-roots']()) {
    const bank = roots[index], size = arrayLength(slotsType, bank);
    const copy = core[`core-new:${slotsType}`](size);
    for (let i = 0; i < size; i++) writeSlot(copy, i, readSlot(bank, i));
    rejectRoot(index, privateValue);
    for (const invalid of [privateValue, readSlot(bank, 2)]) {
      writeSlot(copy, 1, invalid);
      rejectRoot(index, copy);
    }
  }
  rejectRoot(canonical, shortDense);
  writeSlot(wrongSlots, 0, privateValue);
  rejectRoot(canonical, wrongSlots);
  let slot = 0;
  while (readSlot(roots[canonical], slot) === null) slot++;
  writeSlot(wrongSlots, 0, null);
  writeSlot(wrongSlots, slot ^ 1, readSlot(roots[canonical], slot));
  rejectRoot(canonical, wrongSlots);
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
function fixtureValue(vm, variable) {
  let lookup;
  const callback = vm.javascript.callback;
  vm.javascript.callback = function (value) {
    lookup = value;
    return callback.call(this, value);
  };
  try {
    vm.evaluate(`(progn (js:callback (lambda () ${variable})) (values))`, {eof: true});
  } finally {vm.javascript.callback = callback;}
  assert.ok(lookup, 'The callback supplied the fixture lookup.');
  return vm.javascript.link(3, lookup);
}

function rejectMisalignedSerial(vm) {
  const core = vm.vm;
  const readRoots = core[Object.keys(core).find(name => name.startsWith('core-roots:'))];
  // Placing a fresh key in an identity table advances the allocation
  // serial. Find that root without depending on the order of the globals.
  const table = fixtureValue(vm, '*embedded-image-weak-key*');
  const key = vm.javascript.makeText('new key');
  const before = readRoots();
  core['weak-hash-bridge'](1, table, key, null);
  const roots = readRoots();
  const changed = roots.flatMap((x, i) => Object.is(x, before[i]) ? [] : [i]);
  assert.equal(changed.length, 1);
  const [slot] = changed;
  const incoming = roots.slice();
  incoming[slot] |= 1;
  assert.equal(core['core-set-roots'](...incoming), slot + 1);
  assert.equal(readRoots()[slot], roots[slot]);
  assert.equal(vm.evaluate('(eq (gethash *embedded-image-key* *embedded-image-weak-key*) *embedded-image-graph*)').output,
    'T\n', 'A rejected serial leaves identity table lookups intact.');
}

function checkNativeEntries(vm) {
  const hidden = fixtureValue(vm, '(svref *embedded-image-bytes* 0)');
  assert.equal(vm.vm['native-call0'](hidden), null, 'A competing export cannot replace the saved entry.');
  const {entry, worker, bytes} = vm.javascript.nativeCode(fixtureValue(vm, '*image-native-adder*'));
  assert.ok(Number.isInteger(entry) && bytes?.length);
  assert.equal(vm.evaluate('(funcall *image-native-adder* 40)').output, '42\n',
    'The native closure runs its saved entry with its original captured value.');
  return {entry, worker, bytes};
}

// Exercise a saved library larger than the speculative worker's directory.
// The same packet occurs twice, with distinct narrow and wide workers.
async function checkSavedLibrary(vm) {
  const signature = n => [96,n,...Array(n).fill(111),1,111];
  const part = (id, ...data) => [id, ...word(data.length), ...data];
  const owner = [6,0,32,0,18,0,11]; // tail-call RETURN1 on local zero
  const definitions = [
    ...header, ...part(1,4,...signature(2),...signature(5),...signature(17),...signature(1)),
    ...part(2,1,1,109,7,...new TextEncoder().encode('return1'),0,3),
    ...part(3,3,0,1,2), ...part(4,1,112,1,4,4),
    ...part(7,1,7,...new TextEncoder().encode('entries'),1,0),
    ...part(9,1,0,65,0,11,4,1,1,2,3),
  ];
  const bodies = Buffer.from(part(10,3,...owner,...owner,...owner));
  const bytes = section(Uint8Array.from([...definitions, ...bodies]),
    'miricl.entries', [2,2,1,1,6]);
  const module = new WebAssembly.Module(bytes);
  const core = vm.vm, box = fixtureValue(vm, '*embedded-image-bytes*');
  const vector = core['core-object-type'](box), write = core[`core-set:${vector}`];
  const count = Math.floor(1024 / word(bytes.length).length) + 1;
  const library = core[`core-new:${vector}`](count + 1);
  const store = core[`core-set:${core['core-native-bytes-type'].value}`];
  const address = core['javascript-buffer'](bytes.length);
  new Uint8Array(core.memory.buffer, address, bytes.length).set(bytes);
  let code;
  for (let i = 0; i < count; i++) {
    const table = new WebAssembly.Instance(module, {m:{return1: core['native-return1']}}).exports.entries;
    code = core['core-native-code'](null, address, bytes.length);
    const fn = () => core['core-native-function'](table.get(0), null, null, bytes.length, code);
    write(library, i, core['native-attach-direct-root'](fn(), table.get(2), 0));
    if (!i) write(library, count, core['native-attach-direct-root'](fn(), table.get(3), 5));
  }
  write(box, 0, library);
  // A bad signature in an unused slot must fail during restoration.
  const last = definitions.length - 1;
  let valid, invalid;
  try {
    valid = vm.saveImage();
    store(code, last, 2);
    invalid = vm.saveImage();
  } finally {write(box, 0, null);}
  await assert.rejects(loadMiricl(invalid), /wrong function signature/u);
  // Observe only the fixture's own code section. The engine can validate
  // the interface and prepare dispatch without loading any saved bodies.
  const {Module} = WebAssembly;
  let restored, loaded = 0;
  WebAssembly.Module = new Proxy(Module, {construct(target, args) {
    if (Buffer.from(args[0]).includes(bodies)) loaded++;
    return Reflect.construct(target, args);
  }});
  try {
    restored = await loadMiricl(valid);
    assert.equal(loaded, 0, 'Restoring the library leaves its bodies dormant.');
    // Resave before first use, then with both initialized and cold modules.
    for (let pass = 0; pass < 2; pass++) {
      const before = loaded;
      const saved = restored.saveImage();
      restored.close();
      restored = await loadMiricl(saved);
      const vm = restored.vm, read = vm[`core-read:${vector}`];
      const list = read(fixtureValue(restored, '*embedded-image-bytes*'), 0);
      const narrow = read(list, 0), wide = read(list, count), other = read(list, count - 1);
      const entry = (fn, worker = false) => {
        const type = vm['core-object-type'](fn);
        const name = Object.keys(vm).find(name => name.startsWith(`core-read:${type}:`));
        const fields = vm[name](fn), slot = name.split(':')[2].indexOf('e');
        return worker ? entry(fields[slot + 2]) : fields[slot];
      };
      assert.equal(entry(narrow), entry(wide));
      assert.notEqual(entry(narrow), entry(other));
      assert.deepEqual(restored.javascript.nativeCode(wide, true), {entry: 1, worker: 3, bytes});
      assert.equal(loaded, before, 'Saving, restoring and inspecting code leave the library dormant.');
      assert.equal(vm['native-call0'](narrow), narrow);
      assert.equal(loaded, before + 1, 'First use loads only the called module.');
      assert.equal(vm['native-call0'](narrow), narrow);
      assert.equal(entry(wide, true)(wide, ...Array(16).fill(null)), wide);
      assert.equal(entry(wide)(wide, null), wide);
      assert.equal(loaded, before + 1, 'All entries share a single activation.');
      assert.equal(entry(other)(other, null), other);
      assert.equal(loaded, before + 2, 'A distinct module loads on its own first call.');
      assert.deepEqual(restored.javascript.nativeCode(narrow, true), {entry: 1, worker: 2, bytes});
    }
  } finally {
    WebAssembly.Module = Module;
    restored?.close();
  }
}

function checkOpaqueString(vm, assign = false) {
  // Mix instruction markers into ordinary data. A long repetitive suffix
  // exercises the expansion limit while preserving a partial final operand.
  const bytes = Buffer.alloc(300001, 18);
  let state = 1;
  for (let i = 0; i < 60000; i++) {
    state = Math.imul(state, 1664525) + 1013904223;
    bytes[i] = state >>> 24;
  }
  for (let i = 0; i < 60000; i += 23)
    bytes.set([18, 3, 16, 128, 129, 1, 65, 255, 0, 32, 1, 33, 128, 2, 34, 0], i);
  // Alternate context and ordinary digits with the same second byte.
  // The third local digit can have its high bit set before a new marker.
  bytes.set([0, 32, 0, 65, 129, 1, 65, 131, 1, 32, 128, 65, 65, 3, 33, 129, 65,
    32, 255, 128, 255, 65, 4, 65, 32, 0, 65, 5]);
  bytes.set([65, 255], bytes.length - 2);
  const text = bytes.toString('latin1');
  const box = fixtureValue(vm, '*embedded-image-bytes*');
  const type = vm.vm['core-object-type'](box);
  if (assign) vm.vm[`core-set:${type}`](box, 0, vm.javascript.makeText(text));
  assert.equal(vm.javascript.text(vm.vm[`core-read:${type}`](box, 0)), text);
}

function checkScalarWords(vm, assign = false) {
  // The cyclic graph's conses expose mutable 32-bit hashes. Set exact
  // signed endpoints without allocating enough objects to wrap a serial.
  const core = vm.vm;
  const graph = fixtureValue(vm, '*image-reference-graph*');
  const vectorType = core['core-object-type'](graph);
  const read = core[`core-read:${vectorType}`];
  const type = core['core-object-type'](read(graph, 0));
  const fields = core[Object.keys(core).find(name => name.startsWith(`core-read:${type}:`))];
  const write = core[`core-set:${type}`];
  const expected = [1, -1, 2147483647, -2147483648, 63, 64, -64, -65];
  for (const [index, hash] of expected.entries()) {
    const pair = read(graph, index);
    const [, car, cdr] = fields(pair);
    if (assign) write(pair, hash, car, cdr);
    assert.equal(fields(pair)[0], hash);
    assert.equal(cdr, graph);
  }
  // The hashes share a scalar prefix. Only the CAR discovers a child
  // in the first cons, only the CDR in the second, and neither in the last.
  const box = fixtureValue(vm, '*embedded-image-graph*');
  if (assign) {
    const make = core[`core-new:${type}`], first = make(), shared = make(), last = make();
    write(first, 1, shared, shared);
    write(shared, 65, shared, last);
    write(last, 129, first, last);
    core[`core-set:${vectorType}`](box, 4, first);
    // Both fields of this hashless cons need the same identity during restore.
    const cycle = make();
    write(cycle, 0, cycle, cycle);
    core[`core-set:${vectorType}`](box, 5, cycle);
  }
  const first = read(box, 4);
  const [a, shared, alias] = fields(first);
  const [b, self, last] = fields(shared);
  const [c, back, tail] = fields(last);
  assert.deepEqual([a, b, c], [1, 65, 129]);
  assert.equal(alias, shared);
  assert.equal(self, shared);
  assert.equal(back, first);
  assert.equal(tail, last);
  const cycle = read(box, 5), [, car, cdr] = fields(cycle);
  assert.equal(car, cycle);
  assert.equal(cdr, cycle);
}

async function rejectMalformedInstanceImages(vm) {
  const fixture = await fs.readFile(new URL('../soundness-instance-storage.lisp', import.meta.url));
  vm.mountFile('/soundness-instance-storage.lisp', fixture);
  assert.equal((await vm.evaluateAsync('(load "/soundness-instance-storage.lisp")', {eof: true})).output, 'T\n');
  const prepare = '(soundness-instance-storage::prepare)';
  assert.equal(vm.evaluate(prepare, {eof: true}).output, 'T\n');
  const record = fixtureValue(vm, 'soundness-instance-storage::*record*');
  const link = fixtureValue(vm, 'soundness-instance-storage::*link*');
  const core = vm.vm;
  const recordValues = core['core-instance-values'](record);
  const linkValues = core['core-instance-values'](link);
  assert.ok(recordValues && linkValues);
  const type = core['core-object-type'](linkValues);
  const read = core[`core-read:${type}`], write = core[`core-set:${type}`];
  const descriptor = read(linkValues, 0);
  const check = '(eq (soundness-instance-storage::link-target soundness-instance-storage::*link*) soundness-instance-storage::*record*)';
  const owner = fixtureValue(vm, "(find-class 'soundness-instance-storage::child-link)");
  const roots = core[Object.keys(core).find(name => name.startsWith('core-roots:'))]();
  const slotSymbols = core['core-slot-symbol-roots']().map(index => roots[index]);
  const checkDescriptor = words => {
    const candidate = core[`core-new:${type}`](words.length);
    words.forEach((value, i) => write(candidate, i, value));
    return core['core-check-slot-layout'](candidate, owner, ...slotSymbols);
  };
  const layout = read(descriptor, 0), first = read(descriptor, 1), second = read(descriptor, 2);
  assert.equal(checkDescriptor([layout, first, second]), 1);
  assert.equal(checkDescriptor([layout, first]), 0);
  assert.equal(checkDescriptor([layout, second, first]), 0);
  // Matching names at both positions still cannot make one effective slot
  // occupy two locations. The class's current effective list stays intact.
  const repeated = fixtureValue(vm, `(let ((slot (first (miricl-mop:class-slots
    (find-class 'soundness-instance-storage::child-link))))) (list slot slot))`);
  assert.equal(checkDescriptor([repeated, first, first]), 0);
  const payload = fixtureValue(vm, "'soundness-instance-storage::payload");
  const names = read(recordValues, 0), length = core[`core-array:${type}:r`](names);
  const position = Array.from({length: length - 1}, (_, i) => read(names, i + 1)).indexOf(payload);
  assert.ok(position >= 0);
  const instance = 'soundness-instance-storage::*record*';
  const raw = `(miricl-mop:standard-instance-access ${instance} ${position})`;
  const reject = form => `(handler-case (progn ${form} nil) (error () t))`;
  const structure = 'soundness-instance-storage::*link*';
  assert.equal(vm.evaluate(reject(`(miricl-mop:standard-instance-access ${structure} 0)`),
    {eof: true}).output, 'T\n');
  const previous = read(recordValues, position + 1);
  try {
    write(recordValues, position + 1, descriptor);
    for (const form of [raw, `(slot-value ${instance} 'soundness-instance-storage::payload)`])
      assert.equal(vm.evaluate(reject(form), {eof: true}).output, 'T\n');
  } finally {
    write(recordValues, position + 1, previous);
    // The general MOP accessor may have materialized named storage.
    vm.evaluate(`(progn (setf (slot-value ${instance} 'soundness-instance-storage::payload) ${structure}) (values))`, {eof: true});
  }
  const writer = fixtureValue(vm, `(lambda (box) ${reject(`(setf ${raw} (car box))`)})`);
  assert.equal(core['native-call1'](writer, core['native-cons'](descriptor, null)), vm.javascript.true);
  assert.equal(vm.evaluate(`(eq ${raw} ${structure})`, {eof: true}).output, 'T\n');
  // Corrupt local fields or expose otherwise valid private storage through
  // an ordinary rooted vector. Only the graph-wide alias check sees the latter.
  const box = fixtureValue(vm, '*embedded-image-bytes*');
  for (const [array, index, invalid, error = /Invalid instance storage/u] of [
    [linkValues, 0, read(recordValues, 0)], [linkValues, 1, descriptor], [descriptor, 1, second],
    [box, 0, descriptor, /Aliased instance storage/u], [box, 0, linkValues, /Aliased instance storage/u],
  ]) {
    const arrayType = core['core-object-type'](array);
    const previous = core[`core-read:${arrayType}`](array, index);
    const set = core[`core-set:${arrayType}`];
    let saved;
    try {set(array, index, invalid); saved = vm.saveImage();}
    finally {set(array, index, previous);}
    await assert.rejects(loadMiricl(saved), error);
    assert.equal(vm.evaluate(check, {eof: true}).output, 'T\n');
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
  const core = vm.vm;
  const type = value => core['core-object-type'](value);
  const fields = value => {
    const name = Object.keys(core).find(name => name.startsWith(`core-read:${type(value)}:`));
    const signature = name.split(':')[2];
    return {values: core[name](value), mutable: index => /[A-Z]/u.test(signature[index])};
  };
  const setSlot = (array, index, value) => core[`core-set:${type(array)}`](array, index, value);
  const fixtureData = fixtureValue(vm, '*hash-image-alias-fixture*');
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
  const newPacked = core[`core-new:${type(ordinaryVector)}`];
  const duplicate = newPacked(...packed.values.filter((_, i) => !packed.mutable(i)));
  // Omitting the inferred length must never silently resize bad backing storage.
  const emptyBlocks = core[`core-new:${type(rawBlocks)}`](0);
  try {
    setSlot(fixtureData, 2, newPacked(packed.values[1], packed.values[2], emptyBlocks));
    assert.throws(() => vm.saveImage(), /Invalid packed vector/u);
  } finally {setSlot(fixtureData, 2, null);}
  const owner = read(fixtureData, 6);
  const ownerFields = fields(owner).values;
  // Cursor references are exempt from incoming edge counts. Visit the packed
  // vector in slot 5 first so it discovers its own blocks before this cursor.
  const cursor = core[`core-new:${core['core-strong-hash-scan-type'].value}`](left, rawBlocks, null, 0n, null);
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
    [() => setSlot(fixtureData, 6, cursor), () => setSlot(fixtureData, 6, owner),
      /foreign private storage/u],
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
const triggered = section(header, sectionName, trigger);
const javascript = bytes => section(triggered, 'miricl.js.gz', bytes);
const entry = {code: 'export default [{}]', modules: [['example', []]]};
const pack = (...manifests) => gzipSync(JSON.stringify(manifests));
const bundled = javascript(pack(entry));
await assert.rejects(getMiriclAdapter(section(bundled, 'miricl.js.gz', pack(entry))), /Duplicate miricl.js.gz/u);
await assert.rejects(getMiriclAdapter(bundled.subarray(0, bundled.length - 1)), WebAssembly.CompileError);
await assert.rejects(getMiriclAdapter(javascript([1, 2, 3])));
await assert.rejects(getMiriclAdapter(javascript(gzipSync(Uint8Array.of(255)))));
await assert.rejects(getMiriclAdapter(javascript(pack())), /Invalid/u);
await assert.rejects(getMiriclAdapter(javascript(pack(entry, entry))), /Duplicate/u);
await assert.rejects(getMiriclAdapter(javascript(gzipSync(Buffer.alloc(32 * 1024 * 1024 + 1)))),
  /decompression limit/u);
for (const manifest of [
  null, {}, {...entry, code: '\udfff'}, {...entry, standalone: 'true'},
  ...[[], [null], [['', []]], [['bad\u0000name', []]], [['\ud800', []]], [['x', null]],
    [['a', [5]]], [['a', ['\udfff']]], [['a', ['dup', 'dup']]], [['a', []], ['a', []]]]
    .map(modules => ({...entry, modules})),
]) await assert.rejects(getMiriclAdapter(javascript(pack(manifest))), /Invalid|Duplicate/u);
await assert.rejects(loadMiricl(bundled, {imports: {example: {}}}), /Conflicting/u);
await assert.rejects(loadMiricl(bundled, {modules: {example: {}}}), /Conflicting/u);
await assert.rejects(loadMiricl(triggered, {modules: {miriclCore: {}}}), /Conflicting/u);
const modules = {host: {example: undefined}};
for (const moduleMetadata of [
  {missing: {}}, {host: {missing: {}}}, {host: {example: {kind: 4}}},
  {host: {example: {comment: 'unknown field'}}},
]) await assert.rejects(loadMiricl(triggered, {modules, moduleMetadata}), /Unknown|Invalid/u);
const metadata = {get kind() { throw new Error('Read a metadata accessor'); }};
await assert.rejects(loadMiricl(triggered, {modules, moduleMetadata: {host: {example: metadata}}}), /data property/u);
await assert.rejects(loadMiricl(bundled, {jsBundle: pack({...entry, code: 'export default [{x: 1}]'})}),
  /already contains/u);
// The scan must check the rest of the module, including malformed Wasm
// after the adapter and exact name matches among unrelated custom sections.
for (const prefix of [triggered, section(triggered, 'miricl.core', [])])
  await assert.rejects(getMiriclAdapter(Uint8Array.of(...prefix, 1, 1, 255)), WebAssembly.CompileError);
await assert.rejects(getMiriclAdapter(section(triggered, sectionName, fake)), /one embedded/u);
const decorated = section(section(header, '\uFEFF' + sectionName, trigger), sectionName, fake);
assert.deepEqual((await getMiriclAdapter(decorated)).image, decorated);
// The first two gzip bytes can arrive in separate chunks. A response
// decoded by fetch already contains Wasm, even when its URL ends in .gz.
function split(bytes) {
  const chunks = [new Uint8Array(), bytes.subarray(0, 1), bytes.subarray(1, 2), bytes.subarray(2)];
  return new ReadableStream({pull(controller) {
    if (chunks.length) controller.enqueue(chunks.shift());
    else controller.close();
  }});
}
const zipped = gzipSync(decorated);
const archive = new TextEncoder().encode('MIRICLFS');
for (const source of [split(gzipSync(archive)), new Response(split(archive)), gzipSync(archive)])
  assert.deepEqual(await readMiriclFile(source), archive);
for (const raw of [new Uint8Array(), Uint8Array.of(0x1f), Uint8Array.of(0x1f, 0x20, 0x30)])
  assert.deepEqual(await readMiriclFile(split(raw)), raw);
await assert.rejects(readMiriclFile(split(zipped.subarray(0, -1))));
await assert.rejects(readMiriclFile(new Response(archive, {status: 404})), /404/u);
assert.deepEqual(await readMiriclFile(split(gzipSync(triggered))), Uint8Array.from(triggered));
await assert.rejects(getMiriclAdapter(split(gzipSync(triggered).subarray(0, -1))));
await assert.rejects(getMiriclAdapter(split(Uint8Array.of(...triggered, 1, 1, 255))), WebAssembly.CompileError);
await assert.rejects(getMiriclAdapter(new Response(decorated, {status: 404})), /404/u);
await assert.rejects(getMiriclAdapter(new ReadableStream({start(controller) {
  controller.enqueue('not bytes');
  controller.close();
}})), TypeError);
await assert.rejects(getMiriclAdapter(new ReadableStream({pull(controller) {
  controller.error(new Error('Interrupted image download'));
}})), /Interrupted image download/u);
for (const source of [split(zipped), new Response(split(zipped)), split(decorated),
  new Response(split(decorated), {headers: {'Content-Encoding': 'gzip'}})])
  assert.deepEqual((await getMiriclAdapter(source)).image, decorated);
assert.equal(globalThis.embeddedAdapterExecuted, false, 'Malformed Wasm is rejected before embedded JavaScript executes.');
await assert.rejects(SuppliedMiricl.instantiate(section(header, sectionName, trigger)), TypeError);
assert.equal(globalThis.embeddedAdapterExecuted, false, 'An explicitly supplied adapter does not execute an embedded replacement.');
delete globalThis.embeddedAdapterExecuted;

const stub = section(header, sectionName, fake);
for (const [code, reason] of [
  ['export default []', /manifest/u],
  ['export default [null]', /namespace/u],
  ['export default [{}]', /Missing JavaScript export/u],
]) await assert.rejects(loadMiricl(stub, {jsBundle: pack({code, modules: [['example', ['required']]]})}), reason);

for (const filename of [image, scripting]) {
  const original = new Uint8Array(await fs.readFile(filename));
  const module = await WebAssembly.compile(original);
  const sections = WebAssembly.Module.customSections(module, sectionName);
  assert.equal(sections.length, 1, filename + ': matching adapter is embedded');
  assert.deepEqual(WebAssembly.Module.customSections(module, 'miricl.js.gz'), [], filename + ': JS-free image');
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
      (defparameter *embedded-image-bytes* (vector nil))
      (defparameter *embedded-image-graph*
        (let* ((shared (list :shared))
               (graph (vector shared shared *embedded-image-key* nil nil nil)))
          (setf (cdr shared) shared
                (svref graph 3) (vector graph nil -17 graph shared 23 nil graph -1073741824 1073741823))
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
      assert.equal(vm.evaluate(`(progn
        (defparameter *image-native-adder*
          (funcall (miricl-compiler:compile-native
            '(lambda (x) (declare (type integer x) (optimize (debug 1)))
               (lambda (y) (declare (type integer y)) (+ x y)))) 2))
        (and (compiled-function-p *image-native-adder*) (= (funcall *image-native-adder* 40) 42)))`).output, 'T\n');
      const fixture = await fs.readFile(new URL('../fixtures/fasl-load-context.lisp', import.meta.url), 'utf8');
      assert.equal((await vm.evaluateAsync(fixture, {eof: true})).output, 'T\n',
        'Nested compiled LOAD preserves the outer reconstruction context and shared literal graph.');
      rejectMisalignedSerial(vm);
      await rejectMalformedFunctionIndexes(vm, original);
      await rejectAliasedHashImages(vm);
      await rejectMalformedInstanceImages(vm);
    }
    await checkStructReferences(vm, original);
    assert.equal(vm.evaluate('(+ 19 23)').output, '42\n', 'A malformed image leaves the current worker usable.');
    await rejectMalformedColumns(vm, original, module);
    if (filename === scripting) {
      await rejectMalformedDirectories(vm, original);
      await checkReferenceDictionaries(vm, original);
      await checkReferenceRows(vm, original);
      await checkSavedLibrary(vm);
      const integer = await fs.readFile(new URL('../fixtures/image-large-integer.lisp', import.meta.url), 'utf8');
      await vm.evaluateAsync(integer, {eof: true});
    }
    if (filename === image) await checkBytePackets(vm, original);
    await vm.evaluateAsync(wideValues, {eof: true});
    checkScalarWords(vm, true);
    if (filename === scripting) checkOpaqueString(vm, true);
    const native = filename === image && checkNativeEntries(vm);
    assert.equal(vm.evaluate('(check-image-construction)').output, 'T\n');
    const saved = vm.saveImage();
    const savedModule = await WebAssembly.compile(saved);
    assert.deepEqual(WebAssembly.Module.customSections(savedModule, 'miricl.js.gz'), [],
      'A JavaScript-free save has no dependency bundle.');
    assert.deepEqual(WebAssembly.Module.customSections(savedModule, sectionName), sections,
      'Saving retains the matching adapter without duplicating it.');
    const Adapter = vm.adapter.Miricl;
    vm.close(); vm = null;
    const moduleVM = await Adapter.instantiate(savedModule);
    try {
      assert.equal(moduleVM.evaluate('(check-image-short-strings)').output, 'T\n');
      assert.equal(moduleVM.evaluate('(install-image-slot-observer :effective)').output, 'T\n');
      moduleVM.evaluate('(setf (char (svref *image-short-strings* 1) 0) #\\!)');
    } finally {moduleVM.close();}
    const snapshot = new Blob([gzipSync(saved)]);
    vm = await loadMiricl(filename === scripting ? snapshot : snapshot.stream());
    const savedBase = vm.imageBase;
    assert.ok(savedBase.length < original.length, 'The saved base omits the cold library bodies.');
    const bare = await WebAssembly.compile(savedBase);
    const missingGraph = /Missing miricl\.core graph/u;
    await assert.rejects(Adapter.instantiate(savedBase), missingGraph);
    await assert.rejects(Adapter.instantiate(bare), missingGraph);
    const raw = new WebAssembly.Instance(bare);
    assert.throws(() => raw.exports.initialize(0), error =>
      error instanceof WebAssembly.Exception && error.is(raw.exports['missing-image-graph']));
    assert.throws(() => new Adapter(raw), missingGraph);
    await assert.rejects(Adapter.instantiate(section(savedBase, 'miricl.core', [])), /Truncated Miricl image/u);
    await assert.rejects(Adapter.instantiate(section(savedBase, 'miricl.core', [coreImageVersion + 1])),
      /Unsupported Miricl image format/u);
    if (native) assert.deepEqual(checkNativeEntries(vm), native);
    assert.equal(vm.evaluate('(install-image-slot-observer :discriminator)').output, 'T\n');
    const again = await Adapter.instantiate(vm.saveImage());
    try {
      assert.equal(again.evaluate('(check-image-construction :discriminator)').output, 'T\n');
      assert.equal(again.evaluate('*embedded-image-value*').output, '42\n');
      checkScalarWords(again);
      assert.equal(again.evaluate('(and (check-image-short-strings) (check-image-wide-values))').output, 'T\n',
        'A second save preserves named strings, mixed short and long literals and mutable aliases.');
      if (filename === scripting) checkOpaqueString(again);
      if (native) assert.deepEqual(checkNativeEntries(again), native);
      assert.deepEqual(again.imageBase, savedBase, 'A second save preserves the reduced executable.');
    } finally {again.close();}
    checkScalarWords(vm);
    if (filename === scripting)
      assert.equal(vm.evaluate('(check-image-large-integer)').output, 'T\n',
        'Packed integer digits survive both transfer boundaries and a short final chunk.');
    assert.equal(vm.evaluate('(check-image-short-strings)').output, 'T\n',
      'Independent restores retain ordinary strings and their mutable aliases.');
    assert.equal(vm.evaluate('(check-image-wide-values)').output, 'T\n',
      'Double-float bits, packed unsigned elements and random-state words survive restoration.');
    assert.equal(vm.evaluate('(check-image-reference-graph)').output, 'T\n',
      'Wide arrays preserve independent children, sharing and mutable backedges.');
    assert.equal(vm.evaluate('(check-image-reference-rows)').output, 'T\n',
      'Similar reference arrays retain their own storage, cycles and shared values.');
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
           (= (svref nested 8) -1073741824) (= (svref nested 9) 1073741823)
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
assert.deepEqual((await getMiriclAdapter(split(gzipSync(component)))).image, core);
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
