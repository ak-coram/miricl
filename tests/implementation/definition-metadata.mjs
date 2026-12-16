// The reader never sees the source or the compiler's live definition table.
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {dirname, join} from 'node:path';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';

const sections = (await readFile(new URL('./definition-metadata.lisp', import.meta.url), 'utf8'))
  .split(/^;;; ([-a-z]+)\r?\n/mu);
const programs = new Map();
for (let i = 1; i < sections.length; i += 2) programs.set(sections[i], sections[i + 1].trimEnd());
const image = process.argv[2] ?? 'miricl.wasm';
const interpreter = join(dirname(image), 'miricl-interpreter.wasm');
const source = [programs.get('file'), programs.get('supplemental')].join('\n');
const run = (vm, key, revision = 16) => vm.evaluate(programs.get(key),
  {eof: true, source: '/billing.lisp', revision}).output;

function check(vm) {
  for (const key of ['check', 'verify-extra', 'malformed']) assert.equal(run(vm, key), 'T\n');
}
async function checkDefinitions(vm) {
  check(vm);
  const restored = await loadMiricl(vm.saveImage());
  try {
    check(restored);
    assert.match(run(restored, 'trace-and-keep'), /T\n$/u);
    run(restored, 'replace', 17);
    assert.match(run(restored, 'replacement'), /T\n$/u);
  } finally {restored.close();}
}

async function checkSignatureImages(vm) {
  // Use the same rejected Lisp inputs as above. Only the saved copy sees
  // the changed signature, leaving the anchor and the live guest intact.
  let lookup;
  const callback = vm.javascript.callback;
  vm.javascript.callback = function (value) {lookup = value; return callback.call(this, value);};
  try {run(vm, 'signature-fixtures');} finally {vm.javascript.callback = callback;}
  assert.ok(lookup);
  const core = vm.vm;
  const fields = object => {
    const prefix = 'core-read:' + core['core-object-type'](object) + ':';
    return core[Object.keys(core).find(key => key.startsWith(prefix))](object);
  };
  const [, fn, tail] = fields(vm.javascript.link(3, lookup));
  const [, unknown, invalid] = fields(tail);
  const marker = fields(fields(fn)[6])[1], data = fields(marker)[5];
  const [tag, params, anchor] = fields(data), set = core['core-set:' + core['core-cons-type'].value];
  const save = signature => {
    try {set(data, tag, signature, anchor); return vm.saveImage();}
    finally {set(data, tag, params, anchor);}
  };
  assert.ok(invalid);
  for (let scan = invalid; scan !== null;) {
    const [, item, next] = fields(scan);
    await assert.rejects(loadMiricl(save(item)), /Invalid source locations at object .*function (signature|parameter)/u);
    assert.equal(run(vm, 'check'), 'T\n');
    scan = next;
  }
  const restored = await loadMiricl(save(unknown));
  try {assert.equal(run(restored, 'verify-unknown'), 'T\n');} finally {restored.close();}
}
for (const mode of ['file', 'compact', 'block', 'native']) {
  const writer = await loadMiricl(image);
  let file;
  try {
    writer.mountFile('/billing.lisp', source);
    const option = {file: '', compact: ' :compact t', block: ' :block-compile t', native: ''}[mode];
    writer.evaluate(programs.get('compile').replace(':verbose nil', ':verbose nil' + option), {eof: true});
    if (mode === 'native') run(writer, 'bundle');
    file = await writer.readFile(mode === 'native' ? '/native.wasm' : '/billing.wasm');
  } finally {writer.close();}
  const reader = await loadMiricl(mode === 'native' ? image : interpreter);
  try {
    reader.mountFile('/billing.wasm', file);
    run(reader, 'load');
    await checkDefinitions(reader);
  } finally {reader.close();}
}
for (const mode of ['default', 'interpreted', 'compiler-free']) {
  const vm = await loadMiricl(mode === 'compiler-free' ? interpreter : image);
  try {
    if (mode === 'interpreted') run(vm, mode);
    vm.evaluate(source, {eof: true, source: '/billing.lisp', revision: 16});
    await checkDefinitions(vm);
    if (mode === 'compiler-free') await checkSignatureImages(vm);
  } finally {vm.close();}
}
console.log('Definition sites, signatures and documentation survive file compilation and restore.');
