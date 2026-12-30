// The same Lisp contracts run in Node, an offline page and a dedicated worker.
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import fs from 'node:fs/promises';
import path from 'node:path';
import {fileURLToPath} from 'node:url';
import {runInNewContext} from 'node:vm';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {openBrowser} from '../editor-browser.mjs';

const [image = 'miricl.wasm', option] = process.argv.slice(2);
const source = (await Promise.all(['js-interop.lisp', 'js-inspect.lisp'].map(file =>
  fs.readFile(new URL('../fixtures/' + file, import.meta.url), 'utf8')))).join('\n');
const images = [path.join(path.dirname(image), 'miricl-interpreter.wasm'), image];

async function exercise(load, binary, source, compile, expectedHost, ForeignPromise) {
  'use strict';
  const fail = message => { throw Error(message); };
  const require = (value, message) => { if (!value) fail(message); };
  async function closed(work) {
    try { await work; }
    catch (error) {
      require(/closed|disposed|revoked/iu.test(error.message), error.message);
      return;
    }
    fail('VM-owned work outlived close');
  }
  function rejectSave() {
    try { vm.saveImage(); }
    catch (error) {
      require(/idle|busy|active|running|wait|parked|queued|callback/iu.test(error.message), error.message);
      return;
    }
    fail('Saved outstanding promise work');
  }
  const turn = () => new Promise(resolve => setTimeout(resolve, 0));
  const pending = [], errors = [];
  let reads = 0, forbidden = 0, enumerations = 0, listener, frame;
  if (!ForeignPromise && globalThis.document) {
    frame = document.body.appendChild(document.createElement('iframe'));
    ForeignPromise = frame.contentWindow.Promise;
  }
  const rejected = event => { errors.push(event.reason); event.preventDefault(); };
  globalThis.addEventListener?.('unhandledrejection', rejected);
  const identity = value => value;
  const poison = () => { ++forbidden; fail('Unrequested classification or call'); };
  for (const key of ['call', 'apply', 'then']) Object.defineProperty(identity, key, {get: poison});
  const {proxy, revoke} = Proxy.revocable({}, {});
  revoke();
  const probe = {
    printOnce: new Proxy({observed: true}, {
      ownKeys(target) { ++enumerations; return Reflect.ownKeys(target); }
    }),
    identity, symbol: Symbol('key'), poison: new Proxy({}, {get: poison, getPrototypeOf: poison}),
    revoked: proxy, receiver() { return this; },
    inspection() {
      class Record {}
      const graph = {};
      graph.self = graph;
      graph.home = graph.work = {city: 'London'};
      const data = {Name: 'Platter', cheeses: ['Saras del Fen', 'Çuç di Mont'], [this.symbol]: true};
      Object.defineProperties(data, {
        price: {get: poison, enumerable: true}, weight: {set: poison, enumerable: true},
        constructor: {get: poison}, [Symbol.toStringTag]: {get: poison},
        [Symbol.toPrimitive]: {value: poison}, toJSON: {value: poison}, secret: {value: 42},
      });
      const typed = Uint8Array.of(1, 2, 3, 4);
      return {data, graph, typed, buffer: typed.buffer, map: new Map([[graph, data]]),
        set: new Set([1, 2]), symbol: this.symbol, f: identity, box: Object(42),
        class: new Record(), error: new TypeError('secret'), regexp: /secret/g, date: new Date(0),
        sparse: [, undefined], numbers: [null, undefined, true, false, NaN, -0, Infinity, -Infinity, 9007199254740993n],
        malformed: {'\ud800': '\udc02\n'}, revoked: proxy,
        throwing: new Proxy({}, {ownKeys() { throw proxy; }, get: poison})};
    },
    largeGraph() {
      let nested = 'end-of-graph';
      for (let i = 0; i < 2048; ++i) nested = [nested];
      return [...Array(24).fill('a😀'.repeat(1600)), nested];
    },
    child(value) { return Object.assign(Object.create({get inherited() { return this.member; }}), {member: value}); },
    reason: {toString: poison}, trap: new WebAssembly.RuntimeError('user error'), surrogates: '\udc02\x00\ud801',
    checkText(convert) {
      // Move the first pair through all positions after a run of ordinary
      // text. Then truncate it after the high unit. A stale low unit in a
      // reused buffer must never complete it.
      for (const n of [4, 5, 6, 7, 31, 254, 255, 256, 4095]) {
        const prefix = 'λ'.repeat(n);
        const whole = prefix + '🦉';
        require(convert(whole) === whole, 'pair after ordinary text');
        for (const invalid of [whole.slice(0, -1), prefix + '\ud800\ud800\udc00', prefix + '\udc00X']) {
          const error = convert(invalid);
          require(error instanceof TypeError && error.message.includes('index ' + n + '.'),
            'incorrect first malformed position after ordinary text');
        }
      }
      // Include a pair before each error so a character index cannot be
      // mistaken for a JS offset. Exercise full blocks and all short tails.
      for (const suffix of ['', 'abcd']) {
        for (let i = 0; i < 8; ++i) {
          const prefix = '🦉'.repeat(i + 1);
          for (const half of ['\ud800', '\udfff']) {
            const error = convert(prefix + half + suffix);
            require(error instanceof TypeError && error.message.includes('index ' + prefix.length + '.'),
              'wrong decoding error or position');
          }
          const valid = prefix + '\ud7ff\ue000\u{10ffff}\0' + suffix;
          require(convert(valid) === valid, 'string conversion after decoding failure');
        }
      }
      // Vary the size in both directions. The last chunk must never
      // include stale code points from a previous conversion.
      for (const count of [4096, 4097, 0, 3, 5, 4095, 4, 2, 1, 16388, 6]) {
        const text = 'a🦉\0λ'.repeat(count >> 2) + '😀'.repeat(count & 3);
        require(convert(text) === text, 'wrong JS string conversion at length ' + count);
      }
    },
    throwTypeError() { throw new TypeError('unpaired surrogate'); },
    nan: NaN, negativeZero: -0, positiveInfinity: Infinity, negativeInfinity: -Infinity,
    Replacement: class { constructor(value) { return value; } },
    arity(...args) { require(this === probe, 'lost variadic receiver'); return args.length; },
    target(note) {
      const obj = {
        get method() {
          note('get');
          return function () { require(this === obj, 'lost method receiver'); note('old'); };
        },
        replace() { Object.defineProperty(this, 'method', {value() { note('new'); }}); },
        get broken() { throw this; }, fixed: 1
      };
      return obj;
    },
    forbidden: poison,
    throwIt(reason) { throw reason; },
    reject(reason) { return Promise.reject(reason); },
    async rejectLater(reason) { await turn(); throw reason; },
    async delay(value) { await turn(); return value; },
    async *messages() {
      const {port1, port2} = new MessageChannel();
      try {
        yield 20;
        yield new Promise(resolve => {
          port1.onmessage = event => resolve(event.data);
          port2.postMessage(22);
        });
      } finally { port1.close(); port2.close(); }
    },
    subclass(value) { return class extends Promise {}.resolve(value); },
    foreign(value) { return (ForeignPromise ?? Promise).resolve(value); },
    self() { const p = Promise.withResolvers(); p.resolve(p.promise); return p.promise; },
    brokenThen() { return {get then() { throw probe.reason; }}; },
    adopt(reenter) {
      return {get then() {
        reads++;
        require(reenter() === true, 'cannot-await check during adoption');
        return (resolve, reject) => { resolve(42); reject(27); resolve(0); throw Error('after settlement'); };
      }};
    },
    lateThen() { this.late = {}; return Promise.resolve(this.late); },
    poisonThen() { Object.defineProperty(this.late, 'then', {get: poison}); },
    pending() { return new Promise(resolve => pending.push(resolve)); },
    release() {
      const [a, b] = pending.splice(0);
      b(2);
      setTimeout(() => a(1), 0);
    },
    keep(fn, bad, thrown) { Object.assign(this, {fn, bad, thrown}); },
    keepImmediate(fn) { this.immediate = fn; },
    listen(fn) { listener = fn; }
  };
  probe[probe.symbol] = probe;
  Object.defineProperty(probe, 'fixed', {value: 7});
  const options = {modules: {probe}, imports: {interop: {
    sum: (a, b) => a + b, request: text => Promise.resolve(text), identity
  }}, onThreadError: error => errors.push(error)};
  let vm = await load(binary, options);
  const evaluate = async form => (await vm.evaluateAsync(form, {eof: true})).output;
  const check = async name => {
    const output = await evaluate('(' + name + ')');
    require(output === 'T\n', name + ': ' + output);
  };
  async function run() {
    const host = await evaluate('(list (miricl:host-kind) (miricl:node-p) (miricl:browser-p) (miricl:wasi-p))');
    require(host.trim() === expectedHost, host);
    require(vm.evaluate('(check-cannot-await)').output === 'T\n', 'synchronous context');
    await check('check-scalar-interop');
    await check('check-method-interop');
    enumerations = 0;
    await check('check-js-printing');
    require(enumerations === (globalThis.process?.versions?.node ? 0 : 1),
      'Unexpected proxy enumeration count during pretty printing: ' + enumerations);
    await check('check-js-inspect');
    reads = 0;
    await check('check-promises');
    require(reads === 1, 'thenable adopted ' + reads + ' times');
    await check('check-shared-wait');
    await check('check-async-callbacks');
    await check('check-immediate-callbacks');
    require(await probe.immediate(42) === 42, 'immediate entry from JS');
    const ready = Promise.withResolvers();
    probe.onWait = ready.resolve;
    const signaled = check('check-idle-signal');
    const signal = await Promise.race([ready.promise, signaled]);
    // Let the scheduler drain before firing a synchronous external event.
    await turn();
    await turn();
    signal();
    let timer;
    try {
      await Promise.race([signaled, new Promise((_, reject) => {
        timer = setTimeout(() => reject(Error('idle signal lost')), 5000);
      })]);
    } finally { clearTimeout(timer); }
    // No active evaluation. Each invocation must start its own thread.
    const one = probe.fn(1), two = probe.fn(2);
    require(one instanceof Promise && one !== two, 'async callback result');
    require((await Promise.all([one, two])).join() === '1,2', 'concurrent callbacks');
    await probe.bad().then(() => fail('missing rejection'), e => require(/async failure/i.test(e.message), e.message));
    await probe.thrown().then(() => fail('missing throw'), e => require(e === probe.reason, 'altered rejection'));
    require(await probe.fn(42) === 42, 'callback recovery');
    await turn();
    require(!errors.length && forbidden === 0, 'unexpected host operation or rejection: ' + errors.length);
  }
  try {
    vm.mountFile('/interop.lisp', source);
    if (compile) await evaluate('(setq miricl-compiler:*compile-evaluations* nil) (values)');
    await evaluate('(load "/interop.lisp") (values)');
    await check('check-js-full-printing');
    await run();
    if (compile) {
      await evaluate(`(let ((miricl-compiler:*compile-fasl-initializers* nil))
        (compile-file "/interop.lisp" :output-file "/interop.wasm"))
        (load "/interop.wasm") (values)`);
      await run();
      await evaluate('(miricl-compiler:compile-native-bundle "/interop.wasm" "/native.wasm") (load "/native.wasm") (values)');
      await run();
    }
    if (frame) {
      await check('check-listener');
      const target = document.createElement('button');
      target.addEventListener('click', listener);
      require(!target.dispatchEvent(new Event('click', {cancelable: true})), 'event not cancelled');
      target.removeEventListener('click', listener);
      require(target.dispatchEvent(new Event('click', {cancelable: true})), 'listener not removed');
    }
    for (let i = 0; i < 2; i++) {
      const saved = vm.saveImage();
      vm.close();
      await closed(Promise.resolve().then(() => probe.fn(0)));
      vm = await load(saved, options);
      await run();
    }
    // Close with an idle callback queued, then with a callback parked
    // and finally with an evaluation parked on a never-ready promise.
    const saved = vm.saveImage();
    const queued = closed(probe.fn(1));
    rejectSave();
    vm.close();
    await queued;
    // Observe the JSPI entries themselves. Rejecting only the public
    // request can leave the underlying Wasm stack suspended indefinitely.
    const promising = WebAssembly.promising, active = new Set();
    try {
      WebAssembly.promising = fn => {
        const enter = promising(fn);
        return (...args) => {
          const result = enter(...args);
          active.add(result);
          const done = () => active.delete(result);
          result.then(done, done);
          return result;
        };
      };
      vm = await load(saved, options);
    } finally { WebAssembly.promising = promising; }
    await check('check-async-callbacks');
    const waiting = Promise.withResolvers(), release = Promise.withResolvers();
    const callback = closed(probe.fn({then(resolve) {
      waiting.resolve();
      release.promise.then(resolve);
    }}));
    await waiting.promise;
    const blocked = Promise.withResolvers();
    probe.block = () => { blocked.resolve(); return release.promise; };
    const evaluation = closed(evaluate('(check-isolated-rejection)'));
    await Promise.race([blocked.promise, evaluation]);
    require(active.size >= 2, 'missing suspended callback or evaluation');
    rejectSave();
    vm.close();
    vm.close();
    await Promise.all([callback, evaluation]);
    await turn();
    require(!active.size, 'close left a suspended Wasm stack');
    release.resolve(7);
    vm = await load(saved, options);
    // Both instances observe the very same promise. Disposal detaches just
    // one instance. The other still gets the original rejection by identity.
    const peer = await load(saved, options);
    try {
      const entered = Promise.withResolvers(), pendingResult = Promise.withResolvers();
      let joined = 0;
      probe.block = () => { if (++joined === 2) entered.resolve(); return pendingResult.promise; };
      const main = closed(evaluate('(check-isolated-rejection)'));
      const other = peer.evaluateAsync('(check-isolated-rejection)', {eof: true});
      await Promise.race([entered.promise, other, main]);
      require(joined === 2, 'missing concurrent waiter');
      rejectSave();
      vm.close();
      await main;
      pendingResult.reject(probe.reason);
      require((await other).output === 'T\n', 'closing one VM cancelled another');
    } finally { peer.close(); }
    vm = await load(saved, options);
    await check('check-promises');
    // Close from the synchronous start of the operation. Keep its unresolved
    // promise accessible to the host while the replacement VM runs.
    probe.never = new Promise(() => {});
    probe.block = () => { vm.close(); return probe.never; };
    await closed(evaluate('(js:await-invoke (js:module "probe") "block")'));
    vm = await load(saved, options);
    await check('check-method-interop');
    delete probe.never;
    await turn();
    require(!errors.length, 'late completion escaped');
    return true;
  } finally {
    vm.close();
    frame?.remove();
    globalThis.removeEventListener?.('unhandledrejection', rejected);
  }
}

async function buildLoadTimeExample(builder) {
  builder.mountFile('/target-load.lisp', await fs.readFile(new URL('../fixtures/target-load.lisp', import.meta.url)));
  await builder.evaluateAsync('(compile-file "/target-load.lisp" :output-file "/target-load.wasm")');
  assert.equal((await builder.evaluateAsync("(fboundp 'url-backend)")).output, 'NIL\n');
  return builder.readFile('/target-load.wasm');
}

async function browserCases() {
  const {inlineLoaderSource} = await import('../../scripts/build-adapter.mjs');
  const inline = await inlineLoaderSource();
  const browser = await openBrowser();
  try {
    for (const [index, filename] of images.entries()) {
      const page = await browser.open('about:blank');
      await page.command('Network.enable');
      await page.command('Network.emulateNetworkConditions',
        {offline: true, latency: 0, downloadThroughput: 0, uploadThroughput: 0});
      const bytes = 'Uint8Array.fromBase64("' + (await fs.readFile(filename)).toString('base64') + '")';
      const run = inline + '\n(' + exercise + ')(loadMiricl,' + bytes + ',' + JSON.stringify(source) + ',' +
        !!index + ', "(:BROWSER NIL T NIL)")';
      assert.equal(await page.evaluate(run), true);
      const inWorker = worker => page.evaluate('new Promise((resolve, reject) => {' +
        'const url = URL.createObjectURL(new Blob([' + JSON.stringify(worker) + '],{type:"text/javascript"}));' +
        'const w = new Worker(url); w.onmessage = event => {w.terminate(); URL.revokeObjectURL(url); resolve(event.data);};' +
        'w.onerror = event => reject(Error(event.message)); })');
      if (!index) {
        // Build on Node, choose the implementation when Chromium loads the
        // file. The destination here has no native compiler.
        const builder = await loadMiricl(image, {target: 'browser,node'});
        try {
          const library = Buffer.from(await buildLoadTimeExample(builder)).toString('base64');
          assert.equal(await page.evaluate(`(async () => {
            const vm = await loadMiricl(${bytes});
            try {
              vm.mountFile('/target-load.wasm', Uint8Array.fromBase64("${library}"));
              await vm.evaluateAsync('(load "/target-load.wasm")');
              return (await vm.evaluateAsync('(url-backend)')).output;
            } finally {vm.close();}
          })()`), ':BROWSER-FETCH\n');
        } finally {builder.close();}
        assert.equal(await inWorker('onunhandledrejection = e => { e.preventDefault(); postMessage(e.reason); };' +
          'Promise.reject("unobserved control");'), 'unobserved control');
      }
      assert.equal(await inWorker(run + '.then(() => postMessage(true), e => postMessage(e.stack || e.message))'), true);
      await page.close();
    }
    assert.deepEqual(browser.errors, []);
  } finally { await browser.close(); }
}

async function nodeCases() {
  await import('./javascript-inspection.mjs');
  // Check that an unrelated rejection still fails under the same runtime.
  const negative = spawnSync(process.execPath, ['--unhandled-rejections=strict', '-e',
    'Promise.reject(Error("unobserved control"))'], {encoding: 'utf8'});
  if (negative.error) throw negative.error;
  assert.notEqual(negative.status, 0);
  assert.match(negative.stderr, /unobserved control/u);
  const debug = await fs.readFile(new URL('../fixtures/js-debugger.lisp', import.meta.url), 'utf8');
  const terminal = spawnSync(process.execPath, [fileURLToPath(new URL('../../scripts/repl.mjs', import.meta.url)), image],
    {encoding: 'utf8', timeout: 60000,
     input: [debug, 'l', 'obj', '(inspect obj)', '0', 'u', 'q', '(js:pprint obj)', '(js:valuep obj)', 'continue', '(miricl:quit)', ''].join('\n')});
  if (terminal.error) throw terminal.error;
  assert.equal(terminal.status, 0, terminal.stderr);
  const [before, after] = terminal.stdout.split(/\n?JS Object\n/u);
  assert.match(before, /OBJ = #<JS:VALUE Object>.*#<JS:VALUE Object>/su);
  assert.doesNotMatch(before, /only-on-demand/u);
  assert.match(after, /"detail"\s+"only-on-demand".*JS String/su);
  assert.match(terminal.stdout, /#<JS:VALUE \(Object "detail" "only-on-demand"\)>.*\bT\b.*exited/su);
  const example = await fs.readFile(new URL('../../repl/miricl/examples/inspection.lisp', import.meta.url), 'utf8');
  const targets = await fs.readFile(new URL('../fixtures/targets.lisp', import.meta.url));
  for (const target of ['bad', 'all,node', 'browser,browser', 'browser,', 'node,portable'])
    await assert.rejects(loadMiricl(image, {target}), /--target/u);
  for (const [index, filename] of images.entries()) {
    console.log('Checking JavaScript interop in ' + filename);
    const binary = await fs.readFile(filename);
    const builder = await loadMiricl(binary, {target: 'browser'});
    try {
      builder.mountFile('/targets.lisp', targets);
      assert.equal((await builder.evaluateAsync('(load "/targets.lisp")')).output, 'T\n');
      if (index) {
        for (const [selection, expected] of [[':browser', ':BROWSER-FETCH'], ["'(:browser :node)", ':NODE-HTTP']]) {
          await builder.evaluateAsync(`(miricl:select-build-target ${selection})`);
          const library = await buildLoadTimeExample(builder);
          // The destination can install the chosen worker with no Lisp compiler.
          const destination = await loadMiricl(images[0]);
          try {
            destination.mountFile('/target-load.wasm', library);
            await destination.evaluateAsync('(load "/target-load.wasm")');
            assert.equal((await destination.evaluateAsync('(url-backend)')).output, expected + '\n');
          } finally {destination.close();}
          // Changing the build selection after compilation must have no effect.
          await builder.evaluateAsync('(miricl:select-build-target :wasi)');
          await builder.evaluateAsync('(load "/target-load.wasm")');
          assert.equal((await builder.evaluateAsync('(url-backend)')).output, expected + '\n');
          assert.equal((await builder.evaluateAsync("(plusp (miricl-compiler::compiler-primitive 26 #'url-backend))")).output, 'T\n');
          await builder.evaluateAsync("(fmakunbound 'url-backend)");
        }
      }
    } finally {builder.close();}
    await exercise(loadMiricl, binary, source, !!index, '(:NODE T NIL NIL)', runInNewContext('Promise'));
    // Closing a VM with a question outstanding must release its UI even
    // when the application never responds to the prompt.
    const question = Promise.withResolvers();
    const inspecting = await loadMiricl(binary, {
      onInspect(page) {question.resolve(page); return new Promise(() => {});}
    });
    const evaluation = inspecting.evaluateAsync(example);
    const page = await Promise.race([question.promise, evaluation]);
    assert.equal(page.signal.aborted, false);
    const closed = assert.rejects(evaluation, /closed/iu);
    inspecting.close();
    await closed;
    assert.ok(page.signal.aborted);
    const suspending = WebAssembly.Suspending;
    try {
      WebAssembly.Suspending = undefined;
      const vm = await loadMiricl(binary, {modules: {probe: {}}, imports: {interop: {sum: (a, b) => a + b}}});
      try {
        vm.mountFile('/interop.lisp', source);
        vm.evaluate('(load "/interop.lisp")');
        assert.equal((await vm.evaluateAsync('(check-cannot-await)')).output, 'T\n');
      } finally { vm.close(); }
    } finally { WebAssembly.Suspending = suspending; }
  }
  if (option) {
    const result = spawnSync(process.env.WASMTIME ?? 'wasmtime',
      ['run', '-W', 'stack-switching=y', '-S', 'p3=y', '-S', 'http=y', option],
      {input: '(list (miricl:host-kind) (miricl:node-p) (miricl:browser-p) (miricl:wasi-p))\n' +
         '(js-ffi:can-await-p)\n(handler-case (js:await js:+null+) (js:javascript-unavailable () :unavailable))\n' +
         "(inspect '(:platform :train))\n1\nmiricl:*inspected*\nu\ne\n(+ 20 22)\n(miricl:quit)\n",
       encoding: 'utf8', timeout: 30000});
    if (result.error) throw result.error;
    assert.equal(result.status, 0, result.stderr);
    assert.match(result.stdout, /\(:WASI NIL NIL T\)/u);
    assert.match(result.stdout, /NIL.*:UNAVAILABLE.*1\. :TRAIN.*> :TRAIN.*42/su);
  }
}

const watchdog = setTimeout(() => { throw Error('JavaScript interop run timed out'); }, 300000);
try {
  if (option === '--browser') await browserCases();
  else await nodeCases();
  console.log('JavaScript FFI, convenience layer, promise and callback checks passed.');
} finally { clearTimeout(watchdog); }
