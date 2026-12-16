// Run with the matching compiler and compiler-free distribution images.
// node tests/implementation/source-locations.mjs [path/to/miricl.wasm]
import assert from 'node:assert/strict';
import {readFile} from 'node:fs/promises';
import {dirname, join} from 'node:path';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {restoredMarkers} from './restored-text.mjs';

const sections = (await readFile(new URL('./source-locations.lisp', import.meta.url), 'utf8'))
  .split(/^;;; ([-a-z]+)\r?\n/mu);
const programs = new Map();
for (let i = 1; i < sections.length; i += 2) programs.set(sections[i], sections[i + 1].trimEnd());
const compiler = process.argv[2] ?? 'miricl.wasm';
const interpreter = join(dirname(compiler), 'miricl-interpreter.wasm');
const submit = (vm, name, source = 'request.lisp', level = 2) =>
  vm.evaluate(programs.get(name).replace('(debug 2)', '(debug ' + level + ')'),
    {eof: true, source, revision: 7}).output;
function failure(vm, name) {
  try {submit(vm, name);}
  catch (error) {
    assert.equal(error.diagnostic?.kind, 'type-error', error.message);
    return error.diagnostic;
  }
  assert.fail('Expected a type error in ' + name);
}

function checkPrice(vm, level, call = 'invoice-error') {
  const diagnostic = failure(vm, call);
  const frame = diagnostic.frames.find(row => row.name.endsWith('::INVOICE'));
  assert.ok(frame, diagnostic.text);
  const site = frame.site;
  assert.equal(site?.source, 'cost.lisp', diagnostic.text);
  assert.equal(site.revision, 7);
  assert.deepEqual([site.line, site.column], [4, 7]);
  const expression = programs.get('invoice').slice(site.start, site.end);
  assert.equal(expression, '(double-count qty)');
  assert.equal(site.excerpt, level === 3 ? expression : undefined);
  assert.equal(site.expansion[0].operator, 'DOUBLE-COUNT');
  assert.equal(diagnostic.primary.start, site.start);
  assert.ok(diagnostic.frames.every((row, i) => row.id === undefined || row.id === i));
  if (call === 'invoice-error') {
    const listing = submit(vm, 'list-invoice');
    assert.match(listing, /cost\.lisp:4:7[^\n]*DOUBLE-COUNT/u);
    assert.equal(listing.includes(expression), level === 3);
    assert.equal(submit(vm, 'invoice-ok'), '9\n');
  }
}

// Work with the saved graph, after the compiler and lexical debug checks
// have finished. Neither graph mutation nor the JS closure enters history.
function invoiceTable(vm) {
  let fn;
  const callback = vm.javascript.callback;
  vm.javascript.callback = function (value) {
    fn = value;
    return callback.call(this, value);
  };
  try {submit(vm, 'capture');} finally {vm.javascript.callback = callback;}
  assert.ok(fn);
  const core = vm.vm;
  const fields = object => {
    const prefix = 'core-read:' + core['core-object-type'](object) + ':';
    return core[Object.keys(core).find(key => key.startsWith(prefix))](object);
  };
  const id = core['core-vector-type'].value, at = core['core-read:' + id];
  const header = fields(fn);
  const info = header.length === 7 && at(at(at(header[4], 1), 0), 6);
  const table = info ? at(info, 3) : at(fields(header[11])[5], header[12]);
  return {table, info, at, set: core['core-set:' + id], make: core['core-new:' + id]};
}

async function checkImage(vm, native) {
  const {table, info, at, set, make} = invoiceTable(vm);
  const first = at(at(table, 1), 0);
  const invalid = [[table, 0, 100000], [first, 4, -1], [table, 1, make(at(table, 3) - 1)]];
  if (!native) invalid.push([info, 3, null]);
  for (const [object, slot, poison] of invalid) {
    const old = at(object, slot);
    let bytes;
    try {
      set(object, slot, poison);
      bytes = vm.saveImage();
    } finally {set(object, slot, old);}
    await assert.rejects(loadMiricl(bytes), /Invalid source locations at object/u);
    assert.equal(submit(vm, 'invoice-ok'), '9\n');
  }
}

function checkMixed(vm) {
  const listing = submit(vm, 'list-mixed');
  assert.ok(!listing.includes('private-Q8b2'));
  assert.match(listing, /visible-T2v3/u);
  const shown = failure(vm, 'visible').primary;
  assert.equal(shown.source, 'mixed.lisp');
  assert.match(shown.excerpt, /visible-T2v3/u);
  assert.ok(!JSON.stringify(failure(vm, 'private')).includes('private-Q8b2'));
}

function checkProvenance(vm) {
  submit(vm, 'provenance', 'branches.lisp');
  const text = programs.get('provenance');
  for (const [name, expression, steps] of [
    ['forward', '(double-count qty)', ['RETURN-CHILD', 'DOUBLE-COUNT']],
    ['wrapper', '(double-count qty)', ['DOUBLE-COUNT']],
    ['generated', '(generate-charge qty)', ['GENERATE-CHARGE', 'DOUBLE-COUNT']],
    ['sibling', '(double-count qty)', ['DOUBLE-COUNT']],
    ['place', 'broken', ['BROKEN']],
  ]) {
    const report = failure(vm, name);
    const site = report.primary;
    assert.equal(site.source, 'branches.lisp', report.text);
    assert.equal(site.line, text.split('\n').findIndex(line => line.includes('(:' + name + ' ')) + 1);
    assert.equal(text.slice(site.start, site.end), expression, report.text);
    assert.deepEqual(site.expansion.map(row => row.operator), steps, report.text);
    if (name === 'place') assert.equal(site.start, text.lastIndexOf('broken'));
  }
}

function checkClosure(vm) {
  const site = failure(vm, 'closure-error').primary;
  assert.equal(site.source, 'subtotal.lisp');
  assert.equal(programs.get('closure').slice(site.start, site.end), '(double-count x)');
  assert.match(submit(vm, 'closure-listing'), /subtotal\.lisp:4:\d+[^\n]*DOUBLE-COUNT/u);
  assert.equal(submit(vm, 'closure-ok'), '14\n');
}

function checkRetainedText(vm) {
  const markers = ['visible-T2v3', 'labelled.lisp', 'private-Q8b2', 'zero-N26z', 'ordinary-U88c',
    'label-A44v', 'failed-B77w', 'omitted-ZZ25.lisp'];
  assert.deepEqual(restoredMarkers(vm, markers), new Set(['visible-T2v3', 'labelled.lisp']));
}

async function checkSession(image, native) {
  const vm = await loadMiricl(image);
  try {
    assert.equal(submit(vm, 'native'), native ? 'T\n' : 'NIL\n');
    submit(vm, 'invoice', 'cost.lisp');
    checkPrice(vm, 2);
    checkProvenance(vm);
    submit(vm, 'closure', 'subtotal.lisp');
    checkClosure(vm);
    submit(vm, 'retain', 'caller.lisp');
    const nested = failure(vm, 'recursive');
    const callers = nested.frames.filter(frame => frame.name.endsWith('::TOTAL'));
    assert.ok(callers.length >= 2 && callers.every(frame => frame.site?.source === 'caller.lisp'));
    assert.equal(callers[0].site.line, 5);
    assert.ok(callers.slice(1).every(frame => frame.site.line === 6));
    assert.ok(!failure(vm, 'unrelated').frames.some(row => row.name.endsWith('::TOTAL')));
    await checkImage(vm, native);

    submit(vm, 'mixed', 'mixed.lisp');
    checkMixed(vm);
    assert.equal(submit(vm, 'unretained', 'omitted-ZZ25.lisp').split('\n').at(-2), '6');
    submit(vm, 'coordinates', 'labelled.lisp');
    failure(vm, 'failed-price');
    submit(vm, 'histories');
    submit(vm, 'app', 'application.lisp');
    const app = await loadMiricl(await vm.readFile('/price.wasm'));
    try {
      checkRetainedText(app);
      assert.equal(submit(app, 'result'), '9\n');
      checkPrice(app, 2);
      checkClosure(app);
      checkMixed(app);
      submit(app, 'replace', 'replacement.lisp');
      assert.equal(failure(app, 'invoice-error').primary.source, 'replacement.lisp');
      checkPrice(app, 2, 'old-error');
    } finally {app.close();}

    submit(vm, 'invoice', 'cost.lisp', 3);
    checkPrice(vm, 3);
    submit(vm, 'histories');
    const reopened = await loadMiricl(vm.saveImage());
    try {checkPrice(reopened, 3);} finally {reopened.close();}
    submit(vm, 'invoice', 'cost.lisp', 1);
    assert.doesNotMatch(submit(vm, 'list-invoice'), /cost\.lisp/u);
    assert.ok(!failure(vm, 'invoice-error').frames.some(row => row.site?.source === 'cost.lisp'));

    submit(vm, 'initializer', 'initializer.lisp');
    assert.equal(submit(vm, 'hir-validation'), 'T\n');
    if (native) assert.equal(submit(vm, 'native-validation'), 'T\n');
  } finally {vm.close();}
}

// Delete the source, then load each artifact separately. Only the records
// that actually cross the compilation boundary can appear in the report.
async function checkFiles() {
  const vm = await loadMiricl(compiler);
  try {
    vm.mountFile('/price.lisp', programs.get('file'));
    for (const task of ['compile', 'compact', 'block', 'bundle']) submit(vm, task);
    submit(vm, 'discard');
    for (const format of ['hir', 'compact', 'block', 'native']) {
      const artifact = await vm.readFile('/price-' + format + '.wasm');
      const reader = await loadMiricl(format === 'native' ? compiler : interpreter);
      try {
        reader.mountFile('/input.wasm', artifact);
        submit(reader, 'load-file');
        const site = failure(reader, 'file-error').primary;
        assert.match(site.source, /price\.lisp$/u);
        assert.equal(programs.get('file').slice(site.start, site.end), '(pair-cost x)');
        assert.equal(site.expansion[0].operator, 'PAIR-COST');
        assert.match(submit(reader, 'list-file'), /price\.lisp:4:7[^\n]*PAIR-COST/u);
        assert.equal(submit(reader, 'file-ok'), '9\n');
      } finally {reader.close();}
    }
  } finally {vm.close();}
}

await checkSession(compiler, true);
await checkSession(interpreter, false);
await checkFiles();
console.log('Retained locations agree in HIR and native listings, traces, FASLs, and restored applications.');
