import assert from 'node:assert/strict';
import {EventEmitter, on} from 'node:events';
import fs from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {runUpstream} from './suite-report.mjs';
import {checkReduce} from './reduce.mjs';
import {checkDiagnostics} from './diagnostics.mjs';
import './suite-report-check.mjs';
import {enableCompilationStatistics, disableCompilationStatistics, readCompilationStatistics} from '../../scripts/compilation-statistics.mjs';
import {TerminalDebugger} from '../../scripts/terminal-debugger.mjs';
import {openNodeSession} from '../node.mjs';
import {checkPortable} from './portable.mjs';
import {readForms} from './nrepl/wire.mjs';

const site = process.env.MIRICLJ_TEST_SITE ? pathToFileURL(path.resolve(process.env.MIRICLJ_TEST_SITE) + path.sep)
  : new URL('../../build/miriclj/site/', import.meta.url);
const fixture = file => fs.readFile(new URL(file, import.meta.url));
const worksheet = new URL('../../repl/miriclj/', import.meta.url);
const jsPrint = await readForms('../js-print.clj');
const pprint = await readForms('../pprint.clj');
const quit = await readForms('../quit.clj');

async function checkQuit(session, mode) {
  for (const [source, code] of [[quit.finish, 0], [quit.status, 23]]) {
    const result = await session.evaluate(source, {mode});
    assert.equal(result.quit, true);
    assert.equal(result.exitCode, code);
    assert.equal(result.aborted, false);
    assert.equal(result.value, undefined);
    assert.equal(result.output.trim(), ':cleanup');
  }
  const next = await session.evaluate(quit.keyword, {mode});
  assert.equal(next.quit, false);
  assert.equal(next.exitCode, undefined);
  assert.equal(next.value, ':quit');
}

async function checkPprint(session, mode) {
  const run = name => session.evaluate(pprint[name], {file: 'pprint.clj', mode});
  const previous = await run('previous');
  if (mode === 'native') await assert.rejects(run('bad-arity'), /pp/iu);
  const last = await run('pp');
  assert.equal(last.output, previous.value + '\n');
  assert.equal(last.value, 'nil');
  assert.equal((await run('qualified')).output, ':previous\n');
  assert.equal((await run('history')).value, '[3 2 1]');
  const wrapped = (await run('wrap')).output;
  assert.match(wrapped, /\n +:/u);
  assert.match(wrapped, /:alpha \[10\s+20\s+30\]/u);
  assert.match(wrapped, /:beta \[40\s+50\s+60\]/u);
  const record = (await run('record')).output;
  assert.match(record, /^#\S*Parcel\{/u);
  assert.match(record, /:tracking 42/u);
  assert.match(record, /:status :shipped/u);
  assert.equal((await run('simple')).value, 'true');
  assert.equal((await run('traversal')).value, 'true');
  assert.equal((await run('lazy')).value, ':lazy-passed');
  assert.equal((await run('full')).value, ':full-passed');
  assert.match((await run('controls')).value, /^\[true(?: true)*\]$/u);
  assert.match((await run('infinite')).output, /^\(0 1 [\s\d]+\.\.\.\)\n$/u);
  assert.equal((await run('invalid')).value, 'true');
  assert.equal((await run('recovery')).output, ':ready\n');
}

async function checkJavaScript(session, mode) {
  const calls = [];
  function forbidden() {calls.push('inspection hook'); throw new Error('unexpected inspection hook');}
  const shared = {label: 'shared-leaf'};
  const graph = Object.defineProperties({
    home: shared, work: shared, sparse: [, undefined, null], odd: '\ud800',
    map: new Map([['key', new Uint8Array([1, 2])]]), toJSON: forbidden, [Symbol.toPrimitive]: forbidden,
  }, {
    hidden: {value: 'non-enumerable'},
    accessor: {enumerable: true, get: forbidden}, constructor: {get: forbidden},
    [Symbol.toStringTag]: {get: forbidden},
  });
  graph.self = graph;
  const long = 'a'.repeat(20000) + 'string-end';
  const host = {
    graph,
    inventory: [{one: {two: {three: 'depth-end'}}, long}, ...Array(24).fill(0), 'inventory-end'],
    get sum() {
      calls.push('get');
      return function (value) {
        assert.equal(this, host);
        calls.push('call');
        return value + 2;
      };
    },
    argument() {calls.push('argument'); return 40;},
    callWithForty(f) {return f(40);},
    inspectInteger(n) {return typeof n + ':' + String(n);},
    echo(x) {return x;},
    shadowedInstant() {
      return Object.defineProperty(Temporal.Instant.fromEpochNanoseconds(1n), 'epochNanoseconds', {value: 2n});
    },
    probeInstant(visit, leave) {
      const original = Object.getOwnPropertyDescriptor(globalThis, 'Temporal');
      const temporal = globalThis.Temporal, instant = temporal.Instant.fromEpochNanoseconds(1n);
      let lookup = () => {throw new Error('Temporal unavailable');};
      try {
        Object.defineProperty(globalThis, 'Temporal', {configurable: true, get: () => lookup()});
        if (visit(instant)) return false;
        lookup = () => temporal;
        if (!visit(instant)) return false;
        lookup = leave;
        return visit(instant);
      } finally {Object.defineProperty(globalThis, 'Temporal', original);}
    },
    fail() {throw new TypeError('interop test exception');},
  };
  globalThis.miricljInteropTest = host;
  try {
    const file = 'js-interop.clj';
    const result = await session.evaluate((await fixture(file)).toString('utf8'), {file, mode});
    assert.match(result.value, /^\[true(?: true)*\]$/u, mode + ' JavaScript interop');
    const evaluate = name => session.evaluate(jsPrint[name], {file: 'js-print.clj', mode});
    const summary = (await evaluate('summaries')).value;
    for (const kind of ['String', 'Symbol', 'Error', 'Object']) assert.ok(summary.includes(kind), summary);
    assert.doesNotMatch(summary, /private-|shared-leaf|accessor/u);
    async function pretty(name) {
      const {output, value} = await evaluate(name);
      assert.equal(value, 'nil', name);
      return output;
    }
    const visible = await pretty('graph');
    assert.doesNotMatch(visible, /non-enumerable/u);
    const nested = await pretty('nested-graph');
    assert.match(nested, /^\{:graph #\d+=#js \{[\s\S]*\n +\S[\s\S]*\}\}\n$/u);
    assert.doesNotMatch(nested, /non-enumerable/u);
    const hidden = await pretty('hidden');
    assert.match(hidden, /non-enumerable/u);
    for (const text of [visible, nested, hidden]) {
      for (const token of ['#js/Map', '#js/Uint8Array', '#<getter>', '#<hole>', 'undefined', 'null', '\\uD800'])
        assert.ok(text.includes(token), text);
      assert.equal(text.match(/shared-leaf/gu)?.length, 1, text);
      assert.ok(text.match(/#\d+#/gu)?.length >= 2, text);
    }
    assert.match(await pretty('numbers'), /#js \[null undefined true false 42n -0 NaN Infinity\]/u);
    assert.match(await pretty('cut'), /#js.*"A" #<truncated, length 4>/u);
    assert.match(await pretty('width'), /"first"[\s\S]*\n[\s\S]*"third"/u);
    const short = await pretty('short');
    assert.equal(await pretty('expanded'), short);
    assert.match(short, /#<truncated, length \d+>/u);
    assert.doesNotMatch(short, /string-end|depth-end|inventory-end/u);
    const full = await pretty('full');
    assert.equal(await pretty('expanded-full'), full);
    assert.ok(full.includes(long));
    assert.match(full, /depth-end[\s\S]*inventory-end/u);
    assert.doesNotMatch(await pretty('entries'), /inventory-end/u);
    const shallow = await pretty('depth');
    assert.doesNotMatch(shallow, /depth-end|string-end/u);
    assert.match(shallow, /inventory-end/u);
    assert.deepEqual(calls, ['get', 'argument', 'call']);
    const original = Object.getOwnPropertyDescriptor(globalThis, 'crypto');
    const uuid = 'abcdef01-2345-4678-9abc-def012345678';
    const crypto = {randomUUID() {assert.equal(this, crypto); return uuid;}};
    try {
      Object.defineProperty(globalThis, 'crypto', {value: crypto, configurable: true});
      const generate = async () => (await session.evaluate('(random-uuid)', {mode})).value;
      assert.equal(await generate(), `#uuid "${uuid}"`);
      delete crypto.randomUUID;
      assert.match(await generate(), /^#uuid "[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}"$/u);
    } finally {
      if (original) Object.defineProperty(globalThis, 'crypto', original);
      else delete globalThis.crypto;
    }
  } finally {delete globalThis.miricljInteropTest;}
}

function checkInstalledModule(vm) {
  const names = ['miriclj:eval-source', 'miriclj::read-form', 'miriclj::value-get',
    'miriclj.hir::payload', 'miriclj::language-expand', 'miriclj::lower-type', 'miriclj::dispatch-protocol'];
  const bindings = [];
  const callback = vm.javascript.callback;
  vm.javascript.callback = function (binding) {
    bindings.push(binding);
    return callback.call(this, binding);
  };
  try {
    vm.evaluate(`(progn (mapc (lambda (name) (js:callback (symbol-function name))) '(${names.join(' ')})) (values))`);
  } finally {vm.javascript.callback = callback;}

  // The image codec exposes the live Wasm entry and its retained module bytes.
  // Read the actual symbol bindings installed by the overlay.
  assert.equal(bindings.length, names.length);
  let module;
  for (const [i, binding] of bindings.entries()) {
    const type = vm.vm['core-object-type'](binding);
    const reader = Object.keys(vm.vm).find(name => name.startsWith(`core-read:${type}:`));
    assert.ok(reader, names[i]);
    const fields = vm.vm[reader](binding);
    const entry = reader.split(':')[2].indexOf('e');
    assert.equal(typeof fields[entry], 'function', `${names[i]} must have an installed Wasm entry`);
    const code = fields[entry - 1];
    assert.equal(vm.vm['core-object-type'](code), vm.vm['core-native-bytes-type'].value,
      `${names[i]} must retain its Wasm module`);
    module ??= code;
    assert.equal(code, module, `${names[i]} must belong to the packaged frontend module`);
  }
}

async function checkClojureDebugger(session, events) {
  const stops = on(events, 'stopped', {signal: AbortSignal.timeout(60000)});
  function nextStop(running) {
    return Promise.race([stops.next().then(({value}) => value[0]), running.then(result => {
      assert.fail('Expected a debugger stop before evaluation finished: ' + JSON.stringify(result));
    })]);
  }
  async function uninterrupted(source, options) {
    let rejectStop;
    const unexpected = new Promise((_, reject) => {
      rejectStop = stop => reject(new Error('Unexpected debugger stop: ' + stop.condition.message));
    });
    events.once('stopped', rejectStop);
    try {return await Promise.race([session.evaluate(source, options), unexpected]);}
    finally {events.off('stopped', rejectStop);}
  }
  async function returnToRepl(stop, running, options) {
    const restart = stop.restarts.find(restart => restart.description.includes('Return to the Clojure REPL'));
    assert.ok(restart);
    await stop.invokeRestart(restart.id, options);
    const result = await running;
    assert.ok(result.aborted);
    assert.equal(result.diagnostic?.id, stop.diagnostic.id);
    assert.equal(result.value, undefined);
    return result;
  }
  try {
    const example = await fs.readFile(new URL('examples/invoice.clj', worksheet), 'utf8');
    let running = session.evaluate(example, {file: 'examples/invoice.clj', requestId: 'inspect'});
    let stop = await nextStop(running);
    assert.match(stop.condition.message, /Missing unit price/u);
    assert.equal(stop.diagnostic.language, 'clojure');
    assert.equal(stop.diagnostic.phase, 'execution');
    assert.equal(stop.diagnostic.primary.source, 'examples/invoice.clj');
    await assert.rejects(session.evaluate('(inc 0)'), /already in progress/u);
    await assert.rejects(session.vm.terminal.readLine('(inc 0)'), /already in progress/u);
    const frame = name => stop.frames.find(f => f.inspectable && f.name.includes(name));
    const line = frame('price-line');
    assert.match(line.form, /examples\/invoice\.clj:\d+:\d+/u);
    assert.match(line.form, /throw/iu);
    assert.ok(line.locals.some(({name, value}) => name === 'sku' && value === ':cable'));
    assert.ok(frame('subtotal').locals.some(({name, value}) => name === 'paid' && value === '36'));
    assert.ok(frame('invoice').locals.some(({name}) => name === 'order'));
    await assert.rejects(stop.evaluate(line.id, '['), /<debugger>/u);
    stop = await nextStop(running);
    assert.deepEqual((await stop.evaluate(line.id, "[sku quantity (contains? prices sku) 'price-line]")).values,
      ['[:cable 3 false price-line]']);
    stop = await nextStop(running);
    assert.deepEqual((await stop.evaluate(frame('subtotal').id, '[paid (:id order)]')).values,
      ['[36 "A-17"]']);
    assert.equal((await returnToRepl(await nextStop(running), running)).requestId, 'inspect');
    assert.equal((await uninterrupted('(price-line :cable 3 {:cable 4})')).value, '12');
    assert.equal((await uninterrupted('(try (price-line :cable 3 {}) (catch Exception e (:sku (ex-data e))))')).value,
      ':cable');

    running = session.evaluate('(try (price-line :cable 3 {}) (restart :use-total [total] total))');
    stop = await nextStop(running);
    const useTotal = stop.restarts.find(restart => /use-total/iu.test(restart.name));
    assert.ok(useTotal, 'Clojure restart is visible to the MIRICL debugger');
    await stop.invokeRestart(useTotal.id, {frameId: frame('price-line').id, argumentsSource: '[(* quantity 4)]'});
    assert.equal((await running).value, '12');

    running = session.evaluate(jsPrint.debug, {file: 'js-print.clj'});
    stop = await nextStop(running);
    let display = '';
    const terminal = new TerminalDebugger({write: text => {display += text;}});
    terminal.handle({type: 'stopped', stop});
    await terminal.command('frame ' + frame('inspect-js-local').id);
    display = '';
    await terminal.command('locals');
    assert.match(display, /obj = #object\[js\/Object\]/u);
    assert.doesNotMatch(display, /visible-on-demand/u);
    async function frameEval(source) {
      display = '';
      const response = await terminal.command('eval ' + source);
      stop = await nextStop(running);
      terminal.handle({type: 'stopped', stop});
      return response;
    }
    assert.deepEqual((await frameEval(jsPrint.bare)).values, ['#object[js/Object]']);
    assert.doesNotMatch(display, /visible-on-demand/u);
    assert.match((await frameEval(jsPrint.details)).output, /visible-on-demand/u);
    assert.match(display, /visible-on-demand/u);
    assert.deepEqual((await frameEval(jsPrint.converted)).values, ['"visible-on-demand"']);
    await returnToRepl(stop, running);

    const file = 'debug-scope.clj';
    await uninterrupted((await fixture(file)).toString('utf8'), {file});
    running = session.evaluate('(debug-scope/inspect-price {:missing true} 3)');
    stop = await nextStop(running);
    assert.match(stop.condition.message, /Inside the debug expression/u);
    const scope = stop.frames.find(f => f.inspectable && f.form?.includes(file));
    assert.ok(scope, stop.backtrace);
    assert.ok(scope.locals.some(({name}) => name === 'deferred'), 'Displayed the lazy local');
    assert.deepEqual((await stop.evaluate(scope.id, '[(c/get item :quantity) (:missing item) left]')).values,
      ['[3 true 3]']);
    await returnToRepl(await nextStop(running), running, {
      frameId: scope.id, argumentsSource: '(do (swap! observations conj (c/get item :quantity)) [])',
    });
    assert.equal((await uninterrupted('@debug-scope/observations')).value, '[3]',
      'Displaying locals preserved laziness and the restart used the selected frame');

    // A tail recur leaves the annotated expression before reaching the other throw.
    running = session.evaluate('(debug-scope/inspect-price {} 2)');
    stop = await nextStop(running);
    assert.match(stop.condition.message, /Outside the debug expression/u);
    assert.ok(!stop.frames.some(f => f.inspectable && f.form?.includes(file)), 'Stale debug expression');
    await returnToRepl(stop, running);

    // Namespace policy survives later REPL submissions and stays with the definition.
    await uninterrupted('(ns ^:miriclj/debug debug-defaults)');
    await uninterrupted('(defn fail-in-namespace [detail] (throw (ex-info "Namespace error" detail)))');
    await uninterrupted('(defn ^{:miriclj/debug false} disable-debug [item] (fail-in-namespace item))');
    await uninterrupted('(ns user)');
    await uninterrupted('(defn ordinary-caller [order] (debug-defaults/disable-debug order))');
    running = session.evaluate('(ordinary-caller {:sku :cable})');
    stop = await nextStop(running);
    assert.match(stop.condition.message, /Namespace error/u);
    const active = frame('fail-in-namespace');
    assert.ok(active?.locals.some(({name, value}) => name === 'detail' && value === '{:sku :cable}'));
    for (const name of ['disable-debug', 'ordinary-caller'])
      assert.ok(!stop.frames.some(f => f.language === 'clojure' && f.name.includes(name)), name);
    await returnToRepl(stop, running);

    await uninterrupted('(defn price-line [sku quantity prices] (throw (ex-info "New price-line" {})))');
    running = session.evaluate('(invoice {:id 1 :lines [[:cable 3]]} {})');
    stop = await nextStop(running);
    assert.match(stop.condition.message, /New price-line/u);
    assert.ok(!frame('price-line')?.locals.some(({name}) => name === 'unit-price'));
    assert.ok(frame('subtotal'));
    await returnToRepl(stop, running);

    await session.evaluate('(defn one-more [x] (inc x))', {mode: 'hir'});
    running = session.evaluate('(one-more 4)', {mode: 'hir', step: true});
    for (;;) {
      stop = await nextStop(running);
      assert.ok(stop.canStep, stop.condition.message);
      const frame = stop.frames.find(frame => frame.inspectable && /one-more/iu.test(frame.name));
      if (frame) {
        assert.match(frame.form, /repl\.clj:\d+:\d+/u);
        assert.match(frame.form, /inc/iu);
        assert.ok(frame.locals.some(({name, value}) => /\bx\|?$/iu.test(name) && value === '4'));
        break;
      }
      await stop.step('into');
    }
    await stop.resume();
    assert.equal((await running).value, '5');
  } finally {await stops.return();}
}

async function checkPackaged(mode) {
  const started = performance.now();
  const events = new EventEmitter();
  function onDebugger({type, stop}) {
    if (type === 'stopped') assert.ok(events.emit(type, stop), stop.backtrace);
  }
  const session = await openNodeSession({site, onDebugger: mode === 'hir' ? onDebugger : undefined});
  try {
    console.log(`${mode} session ready in ${Math.round(performance.now() - started)} ms`);
    if (mode === 'native') {
      checkInstalledModule(session.vm);
      // The debugger-free session exercises actual host rejection in both
      // modes. A separate session above checks interactive stop handling.
      for (const backend of ['native', 'hir']) await checkDiagnostics(session, backend);
    }
    if (mode === 'hir') await checkClojureDebugger(session, events);
    // Measure the default and an explicit HIR control on the same form.
    // The session has already loaded the compiler and disables compilation of the Lisp bridge.
    enableCompilationStatistics(session.vm);
    try {
      const options = mode === 'hir' ? {mode} : undefined;
      assert.equal((await session.evaluate('(inc 41)', options)).value, '42');
      const counters = await readCompilationStatistics(session.vm);
      assert.equal(counters.some(({rule, count}) => rule === 'lowering/wasm-output-bytes' && count > 0),
        mode === 'native', 'Only the default submission should emit native Wasm.');
    } finally {disableCompilationStatistics(session.vm);}
    const run = async source => (await session.vm.evaluateAsync(source, {eof: true})).output.trim();
    for (const [file, source] of [['probe.lisp', '../probe.lisp'], ['language.lisp', 'language.lisp'],
      ['data-check.lisp', 'data.lisp'], ['hir-check.lisp', 'hir.lisp'],
      ['types.lisp', 'types.lisp'], ['map.lisp', 'map.lisp'], ['packaged.lisp', 'packaged.lisp']]) {
      session.vm.mountFile('/' + file, await fixture(source));
      if (file.endsWith('.lisp')) await run(`(load "/${file}")`);
    }
    assert.equal(await run('(miriclj.hir::check-probe)'), '((42 7) (42 7))');
    assert.equal(await run(`(miriclj::check-packaged-calls :${mode})`), ':PACKAGED-CALLS-PASSED');
    const ledger = 'examples/ledger.clj';
    const example = await session.evaluate(await fs.readFile(new URL(ledger, worksheet), 'utf8'), {mode, file: ledger});
    assert.equal(example.value, '[[100 72 27 37] [100 100 100 100]]');
    const box = await session.evaluate((await fixture('box.clj')).toString('utf8'), {mode, file: 'box.clj'});
    assert.equal(box.value, '[:box 42 :missing 42 42 42]');
    assert.match(await run(`(miriclj::check-sequence-library :${mode})`), /:SEQUENCE-PASSED$/);
    assert.match(await run(`(miriclj::check-types :${mode})`), /:TYPES-PASSED$/);
    assert.equal((await session.evaluate('(let [b (->Box 5)] [(ifn? b) (fn? b) (apply b :value (range))])', {mode})).value,
      '[true false 5]');
    assert.match(await run('(miriclj::check-data)'), /:DATA-PASSED$/);
    assert.match(await run(`(miriclj::check-hir-language :${mode})`), /:HIR-LANGUAGE-PASSED$/);
    assert.match(await run(`(miriclj::check-language :${mode})`), /:LANGUAGE-PASSED$/);
    const interrupted = await session.evaluate('(println "Before interrupt") (miriclj.test/interrupt) 99 ; interrupted-history-marker',
      {mode, requestId: 'stopped'});
    assert.equal(interrupted.requestId, 'stopped');
    assert.equal(interrupted.aborted, true);
    assert.equal(interrupted.value, undefined);
    assert.equal(interrupted.diagnostic, undefined);
    assert.match(interrupted.output, /Before interrupt/u);
    assert.doesNotMatch(await run('(list + ++ +++)'), /interrupted-history-marker/u);
    assert.equal((await session.evaluate('(inc 41)', {mode})).value, '42');
    await checkQuit(session, mode);
    await session.vm.terminal.start();
    await session.vm.terminal.readLine('41\r\n42\r');
    const line = await session.vm.terminal.readLine('(miriclj.test/interrupt :terminal) ; terminal-history-marker');
    assert.match(line.output, /error \[interrupted\].*Test interrupt delivered/iu);
    assert.match(line.output, /<stdin>:3:1/u);
    assert.match((await session.vm.terminal.readLine('(inc 41)')).output, /42\r?\n/u);
    assert.doesNotMatch(await run('(list + ++ +++)'), /terminal-history-marker/u);
    await checkPprint(session, mode);
    await checkJavaScript(session, mode);
    await checkReduce(session, mode);
    if (mode === 'native') await assert.rejects(session.evaluate('#queue (1 2)', {mode}), /#queue expects a vector/u);
    for (const file of ['queue.clj', 'core-async.clj', 'continuations.clj', 'set.clj']) {
      const {value, output} = await session.evaluate((await fixture(file)).toString('utf8'), {file, mode});
      assert.equal(value, 'true', mode + ' ' + file + '\n' + output);
    }
    const arithmetic = 'arithmetic.clj';
    const result = await session.evaluate((await fixture(arithmetic)).toString('utf8'), {file: arithmetic, mode});
    assert.equal(result.value, ':arithmetic-passed', mode + ' arithmetic');
    await checkPortable(session, mode);
  } finally {session.close();}
}

const [command, ...namespaces] = process.argv.slice(2);
if (command && command !== '--suite-only') throw new Error('Usage: run.mjs [--suite-only [namespace ...]]');
if (!command) for (const mode of ['hir', 'native']) await checkPackaged(mode);
await runUpstream(site, namespaces);
