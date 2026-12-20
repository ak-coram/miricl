// node tests/implementation/js-modules.mjs [image.wasm] [wasi-repl.wasm | --browser]
import assert from 'node:assert/strict';
import {spawnSync} from 'node:child_process';
import {mkdir, mkdtemp, readFile, rm, stat, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import path from 'node:path';
import {gzipSync} from 'node:zlib';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {openBrowser} from '../editor-browser.mjs';

const image = await readFile(process.argv.slice(2).find(arg => arg !== '--browser') ?? 'miricl.wasm');
const fixture = file => readFile(new URL('../fixtures/' + file, import.meta.url), 'utf8');
const probes = await fixture('js-modules.lisp');
const pack = (...manifests) => gzipSync(JSON.stringify(manifests));
const sections = (bytes, name) => WebAssembly.Module.customSections(new WebAssembly.Module(bytes), name);
const jsBundle = pack({code: await fixture('js-module-graph.mjs'),
  modules: [['clock', ['reading', 'default', 'value']], ['watch', ['clock']]]});

async function exercise(load, image, jsBundle, probes) {
  let getterCalls = 0, proxyCalls = 0;
  const host = {Use() {}, use(name) {return name;}, get danger() {return ++getterCalls;}};
  host.use.receiver = Object.create({inherited() {}, get danger() {return ++getterCalls;}});
  const unavailable = () => { proxyCalls++; throw new TypeError('Access denied'); };
  host.use.restricted = new Proxy({}, {getOwnPropertyDescriptor: unavailable, ownKeys: unavailable});
  host.use.cyclic = new Proxy({}, {getPrototypeOf() { proxyCalls++; return host.use.cyclic; }});
  const options = {jsBundle, imports: {app: {answer: () => 42}}, modules: {host},
    moduleMetadata: {host: {use: {signature: '(name)', documentation: 'Use name.', source: 'lib.mjs'}}}};
  const first = await load(image, options);
  let saved;
  function check(vm, form) {
    const {output} = vm.evaluate(form, {eof: true});
    if (output !== 'T\n') throw new Error(form + ' returned ' + output);
  }
  try {
    await first.evaluateAsync(probes, {eof: true});
    check(first, '(check-module-registry)');
    check(first, '(check-js-reflection)');
    if (getterCalls) throw new Error('Reflection called the accessor.');
    if (globalThis.process?.versions?.node && proxyCalls) throw new Error('Reflection followed a Node proxy.');
    if (!globalThis.process?.versions?.node) {
      let diagnostic;
      try { first.evaluate('(js:require-module "node:path")'); }
      catch (error) { diagnostic = error.message; }
      if (!/node:path.*Node\.js/su.test(diagnostic)) throw new Error('Missing Node diagnostic: ' + diagnostic);
      check(first, '(equal (js:available-modules) (js:modules))');
    }
    check(first, '(check-module-bindings)');
    const second = await load(image, {jsBundle});
    try {
      await second.evaluateAsync(probes, {eof: true});
      check(second, '(equal (js:modules) \'("clock" "watch"))');
      check(second, '(check-module-bindings)');
    } finally { second.close(); }
    await first.evaluateAsync('(save-with-modules)');
    saved = await first.readFile('/modules.wasm');
  } finally { first.close(); }
  const restored = await load(saved);
  let resaved;
  try {
    check(restored, '(check-restored-modules)');
    resaved = restored.saveImage();
  } finally { restored.close(); }
  const again = await load(resaved);
  try {
    check(again, '(check-restored-modules)');
    // Exercise the same mounted-file service on Node, a page and a worker.
    again.mountFile('/late.mjs', 'export const answer = 42;');
    await again.evaluateAsync('(progn (js:load-module "late" "/late.mjs") (values))', {eof: true});
    check(again, '(js:strict-equal (js:module-export "late" "answer") 42)');
  } finally { again.close(); }
  return resaved;
}

async function checkNode(jsBundle) {
  const project = await mkdtemp(path.join(tmpdir(), 'miricl required modules ő '));
  const folder = path.join(project, 'node_modules', '@fixture', 'tool');
  let vm;
  try {
    await mkdir(folder, {recursive: true});
    const manifest = {dependencies: {'@fixture/tool': '1'}, devDependencies: {missing: '1'}};
    await writeFile(path.join(project, 'package.json'), JSON.stringify(manifest));
    await writeFile(path.join(folder, 'package.json'), JSON.stringify({main: 'index.cjs'}));
    await writeFile(path.join(folder, 'index.cjs'), await fixture('js-node-module.cjs'));
    await writeFile(path.join(project, 'sync.mjs'), await fixture('launcher-js.mjs'));
    await writeFile(path.join(project, 'async.mjs'), await fixture('js-module-graph.mjs'));
    vm = await loadMiricl(image, {jsBundle, moduleDirectory: project, imports: {app: {}}});
    const evaluate = form => vm.evaluate(form, {eof: true}).output;
    assert.equal(evaluate('(js:exports "./test.mjs")'), '("then")\n');
    const available = evaluate('(js:available-modules)');
    assert.match(available, /"@fixture\/tool"/u);
    assert.match(available, /"node:path"/u);
    assert.match(available, /"\.\/test\.mjs"/u);
    assert.doesNotMatch(available, /"missing"/u);
    await assert.rejects(stat(path.join(folder, 'initialized')), {code: 'ENOENT'});
    assert.throws(() => evaluate('(js:module "node:path")'), /node:path.*--prepare-deps/u);
    assert.throws(() => evaluate('(js:require-module "app")'), /app.*host import/u);
    assert.throws(() => evaluate('(js:require-module "./missing.cjs")'), /missing\.cjs.*Cannot find module/su);
    assert.throws(() => evaluate('(js:require-module "./async.mjs")'), /async\.mjs.*top-level await/u);
    assert.equal(evaluate('(js:modules)'), '("./test.mjs")\n');
    assert.equal(evaluate(await fixture('js-node.lisp')), 'T\n');
    await stat(path.join(folder, 'initialized'));
  } finally { vm?.close(); await rm(project, {recursive: true, force: true}); }
}

async function checkVirtualBundles() {
  const pair = {code: 'globalThis.miriclPairLoads++; export default [{value: 20}, {value: 22}];',
    modules: [['second', ['value']], ['first', ['value']]]};
  const counter = {standalone: true, code: 'let n = 0; export function next() { return ++n; }',
    modules: [['counter', ['next']]]};
  const next = n => '(js:strict-equal (js:call (js:module-export "counter" "next")) ' + n + ')';
  const registry = '("counter" "first" "second" "simple")\n';
  const names = ['first', 'second'];
  // Module initialization can throw a primitive. Keep the original value
  // for the host and enough context for a worker to report the failure.
  for (const cause of [null, 'initialization failed']) {
    const broken = pack({...pair, code: 'await Promise.reject(' + JSON.stringify(cause) + ');'});
    await assert.rejects(loadMiricl(image, {jsBundle: broken}), error => {
      assert.ok(error instanceof Error);
      assert.equal(error.cause, cause);
      for (const part of [...names, String(cause)]) assert.ok(error.message.includes(part), error.message);
      return true;
    });
  }
  let vm = await loadMiricl(image, {imports: {app: {}}});
  const evaluate = async form => (await vm.evaluateAsync(form, {eof: true})).output;
  globalThis.miriclPairLoads = 0;
  try {
    vm.mountFile('/pair.gz', pack(pair));
    vm.mountFile('/counter.gz', pack(counter));
    vm.mountFile('/file.mjs', 'globalThis.miriclPairLoads++; export default 42;');
    // Neither synchronous evaluation nor a JS callback can park for I/O.
    // The condition must identify the file without exposing its contents.
    for (const [form, name] of [
      ['(js:bundle-modules "/pair.gz")', 'pair.gz'],
      ['(js:load-module-bundle "/pair.gz")', 'pair.gz'],
      ['(js:load-module "simple" "/file.mjs")', 'file.mjs'],
    ]) {
      const caught = `(handler-case (progn ${form} nil)
        (file-error (c) (equal (file-namestring (file-error-pathname c)) "${name}")))`;
      assert.equal(vm.evaluate(caught, {eof: true}).output, 'T\n', form);
      assert.equal(await evaluate(`(js:from-js (js:call (js:callback (lambda () ${caught}))))`), 'T\n', form);
    }
    assert.deepEqual(await vm.bundleModules('/pair.gz'), names);
    assert.equal(await evaluate('(js:bundle-modules "/pair.gz")'), '("first" "second")\n');
    assert.equal(await evaluate('(js:modules)'), 'NIL\n');
    assert.equal(globalThis.miriclPairLoads, 0);
    assert.deepEqual(await vm.loadModuleBundle('/pair.gz'), names);
    assert.equal(await evaluate('(js:load-module-bundle "/pair.gz")'), '("first" "second")\n');
    assert.equal(globalThis.miriclPairLoads, 1, 'Loading the same graph is idempotent.');

    for (const [bytes, reason] of [
      [pack(counter, counter), /Duplicate/u],
      [pack({...counter, modules: [['app', ['next']]]}), /Conflicting/u],
      [pack({...pair, code: pair.code + '\n// changed'}), /Conflicting/u],
      [pack(counter, {code: 'export default []', modules: [['bad', []]]}), /manifest/u],
      [pack(null), /Invalid/u],
    ]) {
      vm.mountFile('/bad.gz', bytes);
      await assert.rejects(vm.loadModuleBundle('/bad.gz'), reason);
      assert.equal(await evaluate('(js:modules)'), '("first" "second")\n');
    }
    await assert.rejects(evaluate('(js:load-module-bundle "/bad.gz")'), /bad.gz.*Invalid/su);
    assert.equal(globalThis.miriclPairLoads, 1);
    assert.equal(await evaluate('(js:load-module-bundle "/counter.gz")'), '("counter")\n');
    assert.equal(await evaluate(next(1)), 'T\n');
    assert.deepEqual(await vm.loadModuleBundle('/counter.gz'), ['counter']);
    assert.equal(await evaluate(next(2)), 'T\n');

    // A plain ES module needs neither a manifest nor a host-side import.
    // The exported "then" must never be treated as a Promise callback.
    vm.mountFile('/file.mjs', 'export const broken = ;');
    await assert.rejects(evaluate('(js:load-module "simple" "/file.mjs")'), /file\.mjs/u);
    vm.mountFile('/file.mjs', 'throw Object.create(null);');
    await assert.rejects(vm.loadModule('simple', '/file.mjs'), /simple.*unprintable exception/u);
    vm.mountFile('/file.mjs', `
      export let value = 40;
      export function increment() { ++value; }
      export function then() { throw Error("module export invoked by Promise"); }
    `);
    await assert.rejects(vm.loadModule('', '/file.mjs'), /specifier/u);
    await assert.rejects(vm.loadModule('first', '/file.mjs'), /Conflicting/u);
    assert.equal(await evaluate('(js:strict-equal (js:load-module "simple" "/file.mjs") (js:module "simple"))'), 'T\n');
    const {namespace} = await vm.loadModule('simple', '/file.mjs');
    namespace.increment();
    assert.equal(await evaluate('(js:strict-equal (js:module-export "simple" "value") 41)'), 'T\n');
    await evaluate('(progn (js:call (js:module-export "simple" "increment")) (values))');
    assert.equal(namespace.value, 42);
    assert.equal(await evaluate('(js:modules)'), registry);
    for (const path of ['/bad.gz', '/pair.gz', '/counter.gz', '/file.mjs']) await evaluate('(delete-file "' + path + '")');
    const saved = vm.saveImage();
    vm.close();
    vm = await loadMiricl(saved);
    assert.equal(globalThis.miriclPairLoads, 2);
    assert.equal(await evaluate('(js:modules)'), registry);
    assert.equal(await evaluate(next(1)), 'T\n');
    assert.equal(await evaluate('(js:strict-equal (js:module-export "simple" "value") 40)'), 'T\n');
    assert.equal(await evaluate('(probe-file "/file.mjs")'), 'NIL\n');
    assert.equal(await evaluate('(probe-file "/pair.gz")'), 'NIL\n');
    const graphs = sections(saved, 'miricl.js.gz');
    assert.equal(graphs.length, 1);
    assert.deepEqual(sections(vm.saveImage(), 'miricl.js.gz'), graphs);
  } finally { vm.close(); delete globalThis.miriclPairLoads; }
}

async function checkScopedBundles() {
  const graph = (system, version) => ({system, standalone: true, modules: [['widget', ['version', 'getVersion']]],
    code: `export const version = ${version}; export function getVersion() { return version; }`});
  const first = graph('app', 1), second = graph('app/other', 2);
  const unique = {system: 'extra', standalone: true, modules: [['unique', ['answer']]],
    code: 'export const answer = 42;'};
  const hidden = {system: 'private', standalone: true, modules: [['unique', ['answer'], true]],
    code: 'export const answer = 7;'};
  let vm = await loadMiricl(image, {jsBundle: pack(first, unique, hidden)});
  try {
    vm.mountFile('/bindings.lisp', await readFile(new URL('../../compatibility/js-bindings.lisp', import.meta.url)));
    vm.mountFile('/scoped.lisp', await fixture('js-system-modules.lisp'));
    await vm.evaluateAsync('(load "/bindings.lisp") (load "/scoped.lisp")', {eof: true});
    for (const [bytes, reason] of [
      [pack(graph('', 1)), /Invalid/u],
      [pack(graph(null, 1)), /Invalid/u],
      [pack(second, second), /Duplicate/u],
      [pack({...hidden, system: undefined}), /Invalid/u],
      [pack({...hidden, modules: [['unique', ['answer'], 'yes']]}), /Invalid/u],
      [pack(graph('app', 2)), /Conflicting/u],
    ]) {
      vm.mountFile('/invalid.gz', bytes);
      await assert.rejects(vm.loadModuleBundle('/invalid.gz'), reason);
    }
    vm.mountFile('/other.gz', pack(second));
    await vm.loadModuleBundle('/other.gz');
    await vm.loadModuleBundle('/other.gz');
    assert.throws(() => vm.evaluate('(js:module "widget")'), /Ambiguous.*widget.*app, app\/other/u);
    assert.equal(vm.evaluate('(check-system-modules)').output, 'T\n');
    const saved = vm.saveImage();
    vm.close();
    vm = await loadMiricl(saved);
    assert.equal(vm.evaluate('(check-system-modules)').output, 'T\n');
  } finally { vm.close(); }
}

if (process.argv.includes('--browser')) {
  // Transfer all inputs over the debug pipe. This also covers file-free
  // restore and the single-page builder's inline-loader environment.
  const {inlineLoaderSource} = await import('../../scripts/build-adapter.mjs');
  const inline = await inlineLoaderSource();
  const bytes = data => 'Uint8Array.from(atob("' + data.toString('base64') + '"), c => c.charCodeAt(0))';
  const run = inline + '\n(' + exercise + ')(loadMiricl,' + bytes(image) + ',' + bytes(jsBundle) + ',' +
    JSON.stringify(probes) + ')';
  const browser = await openBrowser();
  try {
    const page = await browser.open('about:blank');
    await page.command('Network.enable');
    await page.command('Network.emulateNetworkConditions',
      {offline: true, latency: 0, downloadThroughput: 0, uploadThroughput: 0});
    assert.equal(await page.evaluate(run + '.then(() => true)'), true);
    const worker = run + '.then(() => postMessage(true), error => postMessage(error.message))';
    assert.equal(await page.evaluate('new Promise((resolve,reject) => {' +
      'const url = URL.createObjectURL(new Blob([' + JSON.stringify(worker) + '],{type:"text/javascript"}));' +
      'const w = new Worker(url); w.onmessage = event => { w.terminate(); URL.revokeObjectURL(url); resolve(event.data); };' +
      'w.onerror = event => reject(Error(event.message)); })'), true);
    assert.deepEqual(browser.errors, []);
  } finally { await browser.close(); }
  console.log('Offline JavaScript module loading and restore pass on a browser page and dedicated worker.');
} else {
  const saved = await exercise(loadMiricl, image, jsBundle, probes);
  assert.deepEqual(sections(saved, 'miricl.adapter.gz'), sections(image, 'miricl.adapter.gz'));
  assert.deepEqual(sections(saved, 'miricl.js.gz').map(bytes => Buffer.from(bytes)), [jsBundle]);
  // Dynamic import must not treat a standalone module with this export as a promise.
  const standalone = pack({standalone: true, modules: [['./test.mjs', ['then']]],
    code: 'export function then() { throw Error("export invoked during load"); }'});
  await checkNode(new Blob([standalone]));
  await checkVirtualBundles();
  await checkScopedBundles();
  const wasi = process.argv[3];
  if (wasi) {
    const result = spawnSync(process.env.WASMTIME ?? 'wasmtime',
      ['run', '-W', 'stack-switching=y', '-S', 'p3=y', '-S', 'http=y', wasi],
      {input: '(js:require-module "node:path")\n(js:available-modules)\n(+ 19 23)\n(miricl:quit)\n', encoding: 'utf8', timeout: 30000});
    if (result.error) throw result.error;
    assert.equal(result.status, 0, result.stderr);
    assert.match(result.stdout + result.stderr, /node:path.*JavaScript is unavailable/su);
    assert.match(result.stdout, /NIL.*42/su);
  }
  console.log('JavaScript registry, reflection, per-VM bindings, restart and resave pass.');
}
