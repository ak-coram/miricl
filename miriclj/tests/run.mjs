import assert from 'node:assert/strict';
import {EventEmitter, on} from 'node:events';
import fs from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';
import {runUpstream} from './suite-report.mjs';
import './suite-report-check.mjs';
import {enableCompilationStatistics, disableCompilationStatistics, readCompilationStatistics} from '../../scripts/compilation-statistics.mjs';
import {openNodeSession} from '../node.mjs';

const site = process.env.MIRICLJ_TEST_SITE ? pathToFileURL(path.resolve(process.env.MIRICLJ_TEST_SITE) + path.sep)
  : new URL('../../build/miriclj/site/', import.meta.url);
const fixture = file => fs.readFile(new URL(file, import.meta.url));

async function checkJavaScript(session, mode) {
  const calls = [];
  const host = {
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
    fail() {throw new TypeError('interop test exception');},
  };
  globalThis.miricljInteropTest = host;
  try {
    const file = 'js-interop.clj';
    const result = await session.evaluate((await fixture(file)).toString('utf8'), {file, mode});
    assert.match(result.value, /^\[true(?: true)*\]$/u, mode + ' JavaScript interop');
    assert.deepEqual(calls, ['get', 'argument', 'call']);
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
    const code = fields[3];
    assert.ok(code, `${names[i]} must retain its Wasm module`);
    module ??= code;
    assert.equal(code, module, `${names[i]} must belong to the packaged frontend module`);
  }
}

async function checkHirDebugger(session, events) {
  const stops = on(events, 'stopped', {signal: AbortSignal.timeout(60000)});
  function nextStop(running) {
    return Promise.race([stops.next().then(({value}) => value[0]), running.then(result => {
      assert.fail('Expected a debugger stop before evaluation finished: ' + JSON.stringify(result));
    })]);
  }
  try {
    const example = await fs.readFile(new URL('examples/invoice.clj', site), 'utf8');
    let running = session.evaluate(example, {mode: 'hir', file: 'examples/invoice.clj'});
    let stop = await nextStop(running);
    assert.match(stop.condition.message, /Missing unit price/u);
    const frame = name => stop.frames.find(f => f.inspectable && f.name.includes(name));
    const line = frame('price-line');
    assert.match(line.form, /examples\/invoice\.clj:\d+:\d+ throw/iu);
    assert.ok(line.locals.some(({name, value}) => name.includes('quantity') && value === '3'));
    assert.ok(frame('subtotal').locals.some(({name, value}) => name.includes('paid') && value === '36'));
    assert.ok(frame('invoice').locals.some(({name}) => name.includes('order')));
    const result = await stop.evaluate(line.id, '(miriclj:pr-value miriclj.user::|sku|)');
    assert.deepEqual(result.values, ['":cable"']);
    stop = await nextStop(running);
    const restart = stop.restarts.find(restart => restart.description.includes('Return to the Clojure REPL'));
    assert.ok(restart);
    await stop.invokeRestart(restart.id);
    assert.ok((await running).aborted);

    await session.evaluate('(defn one-more [x] (inc x))', {mode: 'hir'});
    running = session.evaluate('(one-more 4)', {mode: 'hir', step: true});
    for (;;) {
      stop = await nextStop(running);
      assert.ok(stop.canStep, stop.condition.message);
      const frame = stop.frames.find(frame => frame.inspectable && /one-more/iu.test(frame.name));
      if (frame) {
        assert.match(frame.form, /repl\.clj:\d+:\d+ inc/iu);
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
    if (mode === 'native') checkInstalledModule(session.vm);
    if (mode === 'hir') await checkHirDebugger(session, events);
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
    const example = await session.evaluate(await fs.readFile(new URL(ledger, site), 'utf8'), {mode, file: ledger});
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
    await checkJavaScript(session, mode);
    const arithmetic = 'arithmetic.clj';
    const result = await session.evaluate((await fixture(arithmetic)).toString('utf8'), {file: arithmetic, mode});
    assert.equal(result.value, ':arithmetic-passed', mode + ' arithmetic');
  } finally {session.close();}
}

const [command, ...namespaces] = process.argv.slice(2);
if (command && command !== '--suite-only') throw new Error('Usage: run.mjs [--suite-only [namespace ...]]');
if (!command) for (const mode of ['hir', 'native']) await checkPackaged(mode);
await runUpstream(site, namespaces);
