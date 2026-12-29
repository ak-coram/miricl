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
const submit = (vm, name, source = 'request.lisp', level = 2, revision = 7) =>
  vm.evaluate(programs.get(name).replace('(debug 2)', '(debug ' + level + ')'),
    {eof: true, source, revision}).output;
function failure(vm, name, kind = 'type-error') {
  try {submit(vm, name);}
  catch (error) {
    assert.equal(error.diagnostic?.kind, kind, error.message);
    const stack = error.backtrace.split('\n');
    for (const {id, site} of error.diagnostic.frames) {
      if (!site?.source || !site.line) continue;
      const line = stack[id + 1];
      assert.ok(line?.trimStart().startsWith(id + ': ') &&
        line.endsWith(site.source + ':' + site.line + ':' + site.column), error.backtrace);
    }
    if (name === 'unrelated') assert.doesNotMatch(error.backtrace, /caller\.lisp/u);
    if (name === 'hidden-charge') assert.doesNotMatch(error.backtrace, /tests\.lisp/u);
    return error.diagnostic;
  }
  assert.fail('Expected ' + kind + ' in ' + name);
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
    if (level >= 2 || submit(vm, 'native') === 'NIL\n')
      assert.match(listing, /cost\.lisp:4:7[^\n]*DOUBLE-COUNT/u);
    else assert.doesNotMatch(listing, /cost\.lisp/u);
    assert.equal(listing.includes(expression), level === 3);
    assert.equal(submit(vm, 'invoice-ok'), '9\n');
  }
}

// Work with the saved graph, after the compiler and lexical debug checks
// have finished. Neither graph mutation nor the JS closure enters history.
function capturedFunction(vm, capture) {
  let fn;
  const callback = vm.javascript.callback;
  vm.javascript.callback = function (value) {
    fn = value;
    return callback.call(this, value);
  };
  try {submit(vm, capture);} finally {vm.javascript.callback = callback;}
  assert.ok(fn);
  return fn;
}

function record(core, object) {
  const type = core['core-object-type'](object);
  const reader = Object.keys(core).find(key => key.startsWith('core-read:' + type + ':'));
  const signature = reader.split(':')[2];
  const read = () => core[reader](object);
  const write = (slot, value) => {
    const fields = read();
    fields[slot] = value;
    core['core-set:' + type](object, ...fields.filter((_, i) => /[A-Z]/u.test(signature[i])));
  };
  return {read, write};
}

function locationTable(vm, capture = 'capture', method = false) {
  const entry = capturedFunction(vm, capture);
  const core = vm.vm, fields = object => record(core, object).read();
  const id = core['core-vector-type'].value, at = core['core-read:' + id];
  // The method adapter holds the compiled body that owns its source map.
  const fn = method ? fields(entry)[8] : entry;
  const owner = record(core, fn), header = owner.read();
  const descriptor = header.length === 7 && at(at(header[4], 1), 0);
  const info = descriptor && at(descriptor, 6);
  const [, , , , indices, maps] = info ? [] : fields(header[11]);
  const ordinal = header[12];
  const table = info ? at(info, 3) : header[13];
  if (!info) assert.equal(table, at(maps, ordinal));
  const set = core['core-set:' + id], make = core['core-new:' + id], length = core['core-array:' + id + ':r'];
  const replace = value => info ? set(info, 3, value) : owner.write(13, value);
  const copy = (original = table) => {
    const result = make(length(original));
    for (let i = 0; i < length(original); i++) set(result, i, at(original, i));
    return result;
  };
  const view = {fn, table, descriptor, info, maps, indices, ordinal, at, set, make, length, replace, copy};
  if (method) return view;
  const marker = fields(header[6])[1];
  const metadata = fields(marker)[5];
  const [, data, anchor] = fields(fields(metadata)[2]);
  return {...view, anchor, data};
}

// Change both the live count and the map after warming dispatch.
// The markers must remain valid even if the frame can be omitted.
function checkMethodMarkers(vm, level) {
  submit(vm, 'marked-method', 'method.lisp', level);
  const {table, replace, at, set, make, copy} = locationTable(vm, 'capture-price-method', true);
  const run = () => submit(vm, 'choose-price');
  const count = at(table, 3), other = copy();
  const digits = vm.vm['core-new:' + vm.vm['core-digits-type'].value](1);
  try {
    for (let i = 0; i < 8; i++) assert.equal(run(), 'T\n');
    set(table, 3, 0);
    assert.equal(run(), ':REJECTED\n');
    replace(other);
    assert.equal(run(), 'T\n');
    set(other, 3, 0);
    assert.equal(run(), ':REJECTED\n');
    set(other, 3, count);
    for (const malformed of [digits, 7, make(3), make(5)]) {
      replace(malformed);
      assert.equal(run(), ':REJECTED\n');
      replace(other);
      assert.equal(run(), 'T\n');
    }
  } finally {
    set(table, 3, count);
    replace(table);
  }
  assert.equal(run(), 'T\n');
}

// Keep one default-policy caller through warm hits, rebinding and method
// extension. A short map must reject before the same next observable effect.
function checkAccessorMarkers(vm) {
  for (const unit of ['receipts', 'receipt-aliases', 'post-amount', 'checked-post'])
    submit(vm, unit, unit + '.lisp');
  const {table, at, set, replace, copy} = locationTable(vm, 'capture-post');
  const count = at(table, 3), other = copy();
  const done = '((17 NIL 17 42) 17)\n';
  const untouched = '(:REJECTED :OLD)\n', written = '(:REJECTED 17)\n';
  function warm() {
    for (let i = 0; i < 8; i++) assert.equal(submit(vm, 'post'), done);
    assert.equal(submit(vm, 'post-nil'), '((NIL NIL NIL 42) NIL)\n');
  }
  function missing(events) {
    const report = failure(vm, 'missing-receipt', 'unbound-slot');
    const site = report.frames.find(row => row.site?.source === 'post-amount.lisp')?.site;
    assert.ok(site, report.text);
    assert.equal(programs.get('post-amount').slice(site.start, site.end), '(posted-amount source)', report.text);
    assert.equal(submit(vm, 'receipt-effects'), '(23 ' + events + ')\n');
  }
  function prefixes(observe = false) {
    const answers = [];
    let writerOnly = false;
    for (let i = 0; i <= count; i++) {
      try {
        set(table, 3, i);
        const answer = submit(vm, 'post');
        answers.push(answer);
        if (observe) {
          const effects = submit(vm, 'receipt-effects');
          if (answer === untouched) assert.equal(effects, '(:OLD NIL)\n');
          else if (answer === written && effects === '(17 (:WRITE))\n') writerOnly = true;
          else assert.equal(effects, '(17 (:WRITE :READ))\n');
        }
      } finally {set(table, 3, count);}
    }
    if (observe) assert.ok(writerOnly, 'Missing rejection between writer and reader');
    return answers;
  }
  warm();
  const direct = prefixes();
  assert.equal(direct[0], untouched);
  assert.ok(direct.includes(written));
  assert.equal(direct[count], done);
  try {
    replace(other);
    set(table, 3, 0);
    missing('NIL');
    assert.equal(submit(vm, 'post'), done);
  } finally {
    set(table, 3, count);
    replace(table);
  }
  submit(vm, 'ordinary-receipts', 'ordinary-receipts.lisp');
  assert.deepEqual(prefixes(true), direct);
  missing('(:WRITE :READ)');
  assert.equal(submit(vm, 'post'), done);
  submit(vm, 'receipt-aliases');
  warm();
  submit(vm, 'extend-receipts', 'extend-receipts.lisp');
  missing('(:BEFORE :AROUND)');
  assert.equal(submit(vm, 'post'), '((17 NIL (17) 42) 17)\n');
  assert.equal(submit(vm, 'receipt-effects'), '(17 (:BEFORE :AROUND))\n');
}

// A two-argument method tail-calls a four-argument method. At DEBUG 2
// both sites must survive. Keep dispatch classes unchanged on failures.
function checkMethodFrames(vm) {
  const text = programs.get('item-prices');
  const expression = site => site?.source === 'items.lisp' && text.slice(site.start, site.end);
  const checkValues = () => assert.equal(submit(vm, 'item-prices-ok'), '((12 NIL :USD) (21 NIL :USD))\n');
  checkValues();
  for (const [call, expected] of [['bad-net', '(+ (car row) fee)'], ['bad-gross', '(- (cdr row) fee)']]) {
    const report = failure(vm, call);
    const sites = report.frames.map(({site}) => expression(site));
    assert.equal(expression(report.primary), expected, report.text);
    assert.ok(sites.includes(expected), report.text);
    assert.ok(sites.includes('(adjusted-price part row 1 :usd)'), report.text);
    checkValues();
  }
}

// A later marker must consult the live owner even in a previously
// marked frame. A different function cannot clear its caller's site.
function checkLiveMap(vm) {
  const {fn, replace, table, at, set, copy} = locationTable(vm);
  const observer = capturedFunction(vm, 'capture-stack');
  const core = vm.vm;
  const mapAt = index => core['native-call1'](observer, index);
  const count = at(table, 3), other = copy();
  const [depth, saved] = core['native-frame-enter-ready'](fn);
  try {
    core['native-site'](fn, 1);
    assert.equal(core['native-sites-valid'](fn, 1), 1);
    set(table, 3, 0);
    assert.equal(core['native-sites-valid'](fn, 1), 0);
    // Keep the old map invalid until the repeated marker publishes its
    // replacement. Observe the actual index and map through the debugger.
    replace(other);
    assert.equal(core['native-sites-valid'](fn, 1), 1);
    core['native-site'](fn, 1);
    assert.equal(mapAt(1), other);
    set(table, 3, count);
    // Change the arity to obtain a disposable owner. The supplied entry
    // has the direct signature and is never invoked.
    const sibling = core['native-attach-direct-root'](fn, core['native-call4'], 0);
    assert.notEqual(sibling, fn);
    const fields = record(core, sibling);
    assert.equal(fields.read()[13], other);
    assert.ok(fields.read()[10]);
    fields.write(10, null);
    assert.equal(fields.read()[13], null);
    assert.equal(core['native-sites-valid'](sibling, 1), 0);
    assert.equal(mapAt(1), other);
    core['native-site'](observer, 0);
    assert.equal(mapAt(1), other);
    replace(null);
    core['native-site'](fn, 1);
    assert.equal(mapAt(null), null);
    replace(table);
    core['native-site'](fn, 1);
    assert.equal(mapAt(1), table);
    core['native-site'](fn, 0);
    assert.equal(mapAt(null), null);
  } finally {
    set(table, 3, count);
    replace(table);
    core['native-frame-leave'](null, depth, saved, 0);
  }
  checkPrice(vm, 1);
}

// Equivalent integer and floating bounds use the same worker. A bad marker
// must stop both at the same store or exit, even with grouped iterations.
function checkLoopMarkers(vm) {
  submit(vm, 'swap-entries', 'swap.lisp');
  const {table, at, set} = locationTable(vm, 'capture-swap');
  const count = at(table, 3);
  const expected = '(NIL (2 1 4 3 6 5))\n';
  assert.equal(submit(vm, 'swap-float'), expected);
  assert.equal(submit(vm, 'swap-integer'), expected);
  const unchanged = '(NIL (1 2 3 4 5 6))\n';
  assert.equal(submit(vm, 'swap-empty'), unchanged);
  assert.equal(submit(vm, 'swap-empty-float'), unchanged);
  let rejected = false;
  for (let i = 0; i < count; i++) {
    try {
      set(table, 3, i);
      const ordinary = submit(vm, 'swap-float');
      if (ordinary.includes(':REJECTED')) rejected = true;
      assert.equal(submit(vm, 'swap-integer'), ordinary, 'Different effects at source count ' + i);
      assert.equal(submit(vm, 'swap-empty'), submit(vm, 'swap-empty-float'),
        'Different exits at source count ' + i);
    } finally {set(table, 3, count);}
  }
  assert.ok(rejected);
  const report = failure(vm, 'swap-bad-limit');
  const site = report.primary;
  assert.equal(site?.source, 'swap.lisp', report.text);
  assert.equal(programs.get('swap-entries').slice(site.start, site.end), '(< i limit)', report.text);
  assert.equal(submit(vm, 'swap-integer'), expected);
}

// Change the live map during the first callback. When replacing it,
// invalidate only the old copy and keep it invalid through diagnostics.
function callbackMarkers(vm, capture) {
  const {replace, table, at, set, copy, descriptor, info} = locationTable(vm, capture);
  const count = at(table, 3), replacement = copy();
  const shorten = i => () => set(table, 3, i);
  const replaceMap = () => {
    replace(replacement);
    set(table, 3, 0);
  };
  // A portable function reaches the map through a separate debug vector.
  // Both links can change while the callback has control.
  const replaceDebug = info && (() => {
    const debug = copy(info);
    set(debug, 3, replacement);
    set(descriptor, 6, debug);
    set(table, 3, 0);
  });
  function run(name, change, check = submit) {
    const callback = vm.javascript.callback;
    let calls = 0;
    vm.javascript.callback = function (value) {
      if (++calls === 1) change?.();
      return callback.call(this, value);
    };
    try {
      const result = check(vm, name);
      if (change) assert.ok(calls > 0, name);
      return [result, calls];
    } finally {
      vm.javascript.callback = callback;
      set(table, 3, count);
      if (info) set(descriptor, 6, info);
      replace(table);
    }
  }
  return {count, shorten, replaceMap, replaceDebug, replace, run};
}

// Compare a small limit with a wide one, stopping both at the fourth
// call. A shortened map must reject before the same next observable
// effect in either path.
function checkCallbackMarkers(vm) {
  submit(vm, 'visit-charges', 'visits.lisp');
  const {count, shorten, replaceMap, replaceDebug, replace, run} = callbackMarkers(vm, 'capture-visits');
  const done = ['(3 NIL :DONE :TAIL)\n', 4];
  assert.deepEqual(run('short-visits'), done);
  for (let i = 0; i <= count; i++) {
    const ordinary = run('wide-visits', shorten(i));
    if (!i) assert.deepEqual(ordinary, [':REJECTED\n', 1]);
    assert.deepEqual(run('short-visits', shorten(i)), ordinary, 'Changed map count ' + i);
  }
  assert.deepEqual(run('short-visits', replaceMap), done);
  if (replaceDebug) {
    const digits = vm.vm['core-new:' + vm.vm['core-digits-type'].value](1);
    assert.deepEqual(run('short-visits', () => replace(digits)), [':REJECTED\n', 1]);
    assert.deepEqual(run('short-visits', replaceDebug), done);
  }
  const report = failure(vm, 'failed-visit');
  const site = report.frames.find(row => row.site?.source === 'visits.lisp')?.site;
  assert.ok(site, report.text);
  assert.equal(programs.get('visit-charges').slice(site.start, site.end), '(funcall callback x)');
  assert.deepEqual(run('short-visits'), done);
}

// Either a callback or a returning USE-VALUE restart can change the map.
// The first CAR after the join must see that change even when its source
// is identical to the comparison on the quiet path.
function checkChoiceMarkers(vm) {
  for (const unit of ['charge-choice', 'charge-parts', 'resolve-charge'])
    submit(vm, unit, unit + '.lisp');
  const {shorten, replaceMap, run} = callbackMarkers(vm, 'capture-parts');
  for (const [name, calls] of [['local-choice', 0], ['callback-choice', 1], ['restart-choice', 1]]) {
    const bad = 'bad-' + name, done = ['(11 NIL 22 :TAIL)\n', calls];
    assert.deepEqual(run(name), done, name);
    if (calls) {
      // Rejection must precede even a type error in CAR.
      assert.deepEqual(run(name, shorten(0)), [':REJECTED\n', 1], name);
      assert.deepEqual(run(bad, shorten(0)), [':REJECTED\n', 1], bad);
      assert.deepEqual(run(name, replaceMap), done, name);
    }
    const [report, hits] = run(bad, calls ? replaceMap : undefined, failure);
    assert.equal(hits, calls, bad);
    assert.equal(report.primary?.source, 'charge-parts.lisp', report.text);
    for (const [unit, text] of [['charge-parts', '(charge-choice key expected pair)'],
                                ['resolve-charge', '(charge-parts key 1 pair)']]) {
      const site = report.frames.find(row => row.site?.source === unit + '.lisp')?.site;
      assert.ok(site, report.text);
      assert.equal(programs.get(unit).slice(site.start, site.end), text, report.text);
    }
    assert.deepEqual(run(name), done, name);
  }

  // One returning callback and one local path join before an independent
  // choice. Both CAR and CDR must see the live map on the callback path.
  const sides = callbackMarkers(vm, 'capture-side');
  for (const [part, local, fresh] of [['head', 11, 33], ['tail', 22, 44]]) {
    const name = 'callback-' + part, bad = 'bad-' + name;
    const answer = n => '(' + n + ' :' + part.toUpperCase() + ')\n';
    assert.deepEqual(sides.run('local-' + part), [answer(local), 0]);
    assert.deepEqual(sides.run(name, sides.shorten(0)), [':REJECTED\n', 1]);
    assert.deepEqual(sides.run(bad, sides.shorten(0)), [':REJECTED\n', 1]);
    const [report, hits] = sides.run(bad, sides.replaceMap, failure);
    assert.equal(hits, 1);
    const site = report.primary;
    assert.equal(site?.source, 'charge-parts.lisp', report.text);
    assert.equal(programs.get('charge-parts').slice(site.start, site.end),
      '(select-charge key expected head-p pair fallback)', report.text);
    assert.deepEqual(sides.run(name, sides.replaceMap), [answer(fresh), 1]);
    assert.deepEqual(sides.run(name), [answer(fresh), 1]);
  }
}

async function rejectImages(vm, {at, set}, invalid) {
  for (const [object, slot, poison, replaceOwnerMap] of invalid) {
    const old = at(object, slot);
    let bytes;
    try {
      set(object, slot, poison);
      replaceOwnerMap?.(poison);
      bytes = vm.saveImage();
    } finally {
      set(object, slot, old);
      replaceOwnerMap?.(old);
    }
    await assert.rejects(loadMiricl(bytes), /Invalid source locations at object/u);
    assert.equal(submit(vm, 'invoice-ok'), '9\n');
  }
}

async function checkImage(vm, native) {
  const graph = locationTable(vm);
  const {table, info, anchor, data, maps, ordinal, at, set, make} = graph;
  const first = at(at(table, 2), 0);
  // A valid operation descriptor cannot serve as a definition anchor.
  const invalid = [[table, 0, at(table, 0) + 1], [first, 0, -1], [table, 2, make(0)],
    [table, 1, at(first, 1)], [table, 3, at(table, 3) - 1], [anchor, 0, at(anchor, 0) & ~8]];
  // The anchor is an independently valid single-site stream. Changing
  // just the count would only exercise the trailing-byte check.
  const short = make(4), pool = make(1);
  set(pool, 0, anchor);
  [at(table, 0), data, pool, 1].forEach((value, i) => set(short, i, value));
  assert.ok(at(table, 3) > 1);
  // Keep the owner and directory in agreement to isolate marker coverage.
  for (const poison of [null, short]) {
    invalid.push(native ? [maps, ordinal, poison, graph.replace] : [info, 3, poison]);
  }
  if (native) {
    // Even an equivalent map is invalid if just one edge was replaced.
    const other = graph.copy();
    invalid.push([maps, ordinal, other]);
    let mismatch, shared;
    try {
      graph.replace(other);
      mismatch = vm.saveImage();
      set(maps, ordinal, other);
      shared = vm.saveImage();
    } finally {
      set(maps, ordinal, table);
      graph.replace(table);
    }
    await assert.rejects(loadMiricl(mismatch), /Invalid source locations at object/u);
    assert.equal(submit(vm, 'invoice-ok'), '9\n');
    const restored = await loadMiricl(shared);
    try {checkPrice(restored, at(graph.indices, ordinal) === null ? 1 : 2);}
    finally {restored.close();}
  }
  await rejectImages(vm, graph, invalid);
}

async function checkUnopenedChild(vm) {
  submit(vm, 'native-owner', 'factory.lisp');
  const graph = locationTable(vm, 'capture-factory');
  const {table, maps, indices, ordinal, at, length} = graph;
  const id = Array.from({length: length(maps)}, (_, i) => i)
    .find(i => i !== ordinal && at(maps, i) && at(indices, i) === null);
  assert.ok(id !== undefined);
  const child = at(maps, id);
  assert.notEqual(at(child, 0), at(table, 0));
  await rejectImages(vm, graph, [[child, 0, at(table, 0)], [maps, id, null]]);
  const restored = await loadMiricl(vm.saveImage());
  try {assert.equal(submit(restored, 'factory-ok'), '6\n');} finally {restored.close();}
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
  const markers = ['visible-T2v3', 'labelled.lisp', 'ordinary.lisp', 'private-Q8b2', 'zero-N26z', 'ordinary-U88c',
    'label-A44v', 'failed-B77w', 'omitted-ZZ25.lisp', 'available-now'];
  assert.deepEqual(restoredMarkers(vm, markers), new Set(['visible-T2v3', 'labelled.lisp', 'ordinary.lisp']));
}

function checkDefault(vm) {
  for (const [call, program, path, spelling] of [
    ['failed-price', 'default', 'ordinary.lisp', '(+ #|ordinary-U88c|# qty 2)'],
    ['caught-error', 'default', 'ordinary.lisp', '(1+ qty)'],
    ['lexical-error', 'lexical', 'discount.lisp', '(+ price 5)'],
    ['inline-error', 'inline', 'inline-tax.lisp', '(+ n 5)'],
  ]) {
    const report = failure(vm, call);
    const site = report.frames.find(row => row.site?.source === path)?.site;
    assert.ok(site, report.text);
    assert.equal(programs.get(program).slice(site.start, site.end), spelling, report.text);
    assert.equal(site.excerpt, undefined);
  }
}

function checkPredicates(vm) {
  const source = programs.get('predicates');
  for (const [call, expression] of [
    ['empty', '(endp items)'], ['small', '(< price 8)'], ['negated', '(endp lines)'],
    ['optional', '(endp orders)'], ['captured', '(endp rows)'],
    ['shown-charge', '(endp queue)'], ['shown-items', '(1+ price)'],
  ]) {
    const report = failure(vm, call);
    const site = report.frames.find(row => row.site?.source === 'tests.lisp')?.site;
    assert.ok(site, report.text);
    assert.equal(source.slice(site.start, site.end), expression, report.text);
    assert.equal(site.excerpt, undefined);
  }
  // The direct reads leave the recursive call visible in its caller.
  const dotted = failure(vm, 'dotted-charges');
  const sites = dotted.frames.filter(({site}) => site?.source === 'tests.lisp')
    .map(({site}) => source.slice(site.start, site.end));
  assert.equal(sites[0], '(endp items)', dotted.text);
  assert.ok(sites.slice(1).includes('(sum-charges (rest items))'), dotted.text);
  const hidden = failure(vm, 'hidden-charge');
  assert.ok(!hidden.frames.some(row => row.site?.source === 'tests.lisp'), hidden.text);
  // An out-of-line callback may still have the enclosing MAPC as its caller.
  const walk = failure(vm, 'hidden-items');
  assert.ok(!walk.frames.some(({site}) => site?.source === 'tests.lisp' &&
    source.slice(site.start, site.end) === '(1+ cost)'), walk.text);
  assert.equal(submit(vm, 'correct-charges'), '(0 2 1 5 6 7 8 0 0)\n');
}

async function checkSession(image, native) {
  const vm = await loadMiricl(image);
  try {
    assert.equal(submit(vm, 'native'), native ? 'T\n' : 'NIL\n');
    submit(vm, 'invoice', 'cost.lisp');
    checkPrice(vm, 2);
    if (native) assert.equal(submit(vm, 'detached-listing'), 'T\n');
    checkProvenance(vm);
    submit(vm, 'closure', 'subtotal.lisp');
    checkClosure(vm);
    if (native) {
      submit(vm, 'item-prices', 'items.lisp');
      checkMethodFrames(vm);
    }
    submit(vm, 'retain', 'caller.lisp');
    const nested = failure(vm, 'recursive');
    const callers = nested.frames.filter(frame => frame.name.endsWith('::TOTAL'));
    assert.ok(callers.length >= 2 && callers.every(frame => frame.site?.source === 'caller.lisp'));
    assert.equal(callers[0].site.line, 5);
    assert.ok(callers.slice(1).every(frame => frame.site.line === 6));
    assert.ok(!failure(vm, 'unrelated').frames.some(row => row.name.endsWith('::TOTAL')));
    const current = failure(vm, 'current').primary;
    assert.equal(current.source, 'request.lisp');
    assert.match(current.excerpt, /available-now/u);
    await checkImage(vm, native);

    submit(vm, 'mixed', 'mixed.lisp');
    checkMixed(vm);
    submit(vm, 'unretained', 'omitted-ZZ25.lisp');
    assert.equal(submit(vm, 'default', 'ordinary.lisp').split('\n').at(-2), '6');
    submit(vm, 'lexical', 'discount.lisp');
    submit(vm, 'inline', 'inline-tax.lisp');
    submit(vm, 'coordinates', 'labelled.lisp');
    submit(vm, 'predicates', 'tests.lisp');
    checkPredicates(vm);
    checkDefault(vm);
    submit(vm, 'histories');
    submit(vm, 'app', 'application.lisp');
    const app = await loadMiricl(await vm.readFile('/price.wasm'));
    try {
      checkRetainedText(app);
      assert.equal(submit(app, 'result'), '9\n');
      checkPrice(app, 2);
      checkPredicates(app);
      checkDefault(app);
      checkClosure(app);
      if (native) checkMethodFrames(app);
      checkMixed(app);
      submit(app, 'replace', 'replacement.lisp');
      assert.equal(failure(app, 'invoice-error').primary.source, 'replacement.lisp');
      checkPrice(app, 2, 'old-error');
      submit(app, 'replace', 'cost.lisp', 1, 'saved-v2');
      const updated = failure(app, 'invoice-error').primary;
      assert.equal(updated.source, 'cost.lisp');
      assert.equal(updated.revision, 'saved-v2');
      assert.equal(Array.from(programs.get('replace')).slice(updated.start, updated.end).join(''), '(+ 5 qty)');
      checkPrice(app, 2, 'old-error');
    } finally {app.close();}

    submit(vm, 'invoice', 'cost.lisp', 3);
    checkPrice(vm, 3);
    assert.equal(submit(vm, 'mixed-session').trimEnd().split('\n').at(-1), 'T');
    submit(vm, 'histories');
    const reopened = await loadMiricl(vm.saveImage());
    try {
      checkPrice(reopened, 3);
      assert.equal(submit(reopened, 'expired-session'), 'T\n');
    } finally {reopened.close();}
    submit(vm, 'invoice', 'cost.lisp', 1);
    checkPrice(vm, 1);
    if (native) checkLiveMap(vm);
    await checkImage(vm, native);
    // Churn the bounded ring used only for one-shot input.
    submit(vm, 'portable');
    try {for (let i = 0; i < 520; i++) submit(vm, 'refresh');}
    finally {submit(vm, 'restore-mode');}
    assert.equal(submit(vm, 'expired-session'), 'T\n');
    checkDefault(vm);
    checkPrice(vm, 1);
    submit(vm, 'invoice', 'cost.lisp', 0);
    assert.doesNotMatch(submit(vm, 'list-invoice'), /cost\.lisp/u);
    assert.ok(!failure(vm, 'invoice-error').frames.some(row => row.site?.source === 'cost.lisp'));

    submit(vm, 'initializer', 'initializer.lisp');
    assert.equal(submit(vm, 'packed-locations'), 'T\n');
    if (native) assert.equal(submit(vm, 'detached-locations'), 'T\n');
    assert.equal(submit(vm, 'hir-validation'), 'T\n');
    checkCallbackMarkers(vm);
    if (native) {
      assert.equal(submit(vm, 'native-validation'), 'T\n');
      submit(vm, 'portable');
      try {submit(vm, 'native-owner', 'factory.lisp');} finally {submit(vm, 'restore-mode');}
      assert.equal(submit(vm, 'native-owner-validation'), 'T\n');
      await checkUnopenedChild(vm);
      assert.equal(submit(vm, 'loop-closures').trim().split('\n').at(-1), '(2 NIL 4)');
      checkLoopMarkers(vm);
      for (const level of [1, 2]) checkMethodMarkers(vm, level);
      checkAccessorMarkers(vm);
      checkChoiceMarkers(vm);
    }
  } finally {vm.close();}
}

// Delete the source, then load each artifact separately. Only the records
// that actually cross the compilation boundary can appear in the report.
async function checkFiles(defaultPolicy = false) {
  const vm = await loadMiricl(compiler);
  try {
    const text = defaultPolicy ? programs.get('file').replace('(declare (optimize (debug 2)))', '') : programs.get('file');
    vm.mountFile('/price.lisp', text);
    for (const task of ['compile', 'compact', 'block', 'bundle']) submit(vm, task);
    submit(vm, 'discard');
    const readers = [['hir', interpreter], ['compact', interpreter], ['block', interpreter], ['native', compiler]];
    if (defaultPolicy) readers.push(['native', interpreter]);
    for (const [format, image] of readers) {
      const artifact = await vm.readFile('/price-' + format + '.wasm');
      const reader = await loadMiricl(image);
      try {
        reader.mountFile('/input.wasm', artifact);
        submit(reader, 'load-file');
        const site = failure(reader, 'file-error').primary;
        assert.match(site.source, /price\.lisp$/u);
        assert.equal(text.slice(site.start, site.end), '(pair-cost x)');
        assert.equal(site.expansion[0].operator, 'PAIR-COST');
        const listing = submit(reader, 'list-file');
        if (defaultPolicy && format === 'native') assert.doesNotMatch(listing, /price\.lisp/u);
        else assert.match(listing, /price\.lisp:4:7[^\n]*PAIR-COST/u);
        assert.equal(submit(reader, 'file-ok'), '9\n');
      } finally {reader.close();}
    }
  } finally {vm.close();}
}

await checkSession(compiler, true);
await checkSession(interpreter, false);
await checkFiles();
await checkFiles(true);
console.log('Retained locations agree in HIR and native listings, traces, FASLs, and restored applications.');
