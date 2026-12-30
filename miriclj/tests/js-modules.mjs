// node miriclj/tests/js-modules.mjs [image] [nrepl]
import assert from 'node:assert/strict';
import {copyFile, mkdir, mkdtemp, readFile, rm, stat, writeFile} from 'node:fs/promises';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {gzipSync} from 'node:zlib';
import {HostLoopback} from '../../scripts/host-loopback.mjs';
import {loadMiricl} from '../../scripts/miricl-loader.mjs';
import {editorPort} from './nrepl/application.mjs';
import {connect, readForms} from './nrepl/wire.mjs';

const [image = 'build/miriclj/miriclj-image.wasm', library = 'miriclj-nrepl.wasm'] = process.argv.slice(2);
const forms = await readForms('../js-modules.clj');
const specifier = '@sample/tools/client';
let getters = 0;
const host = {
  default: 'export', Case: 'A', case: 'b', 'two words': 'spaced', number: 7, missingValue: undefined,
  Box: class {constructor(number) {this.number = number;} readValue() {return this.number;}},
  Problem: class extends Error {},
  get costly() {getters++; return 'observed';},
  useState(x) {return x + 1;},
  inc(x) {return x + 10;},
  notify(callback) {return callback(8);},
  slice(end) {return Promise.resolve('😀'.slice(0, end));},
  method() {return this === host ? 'receiver' : this === undefined ? 'detached' : 'other';},
  fail() {throw new Error('module failure');},
};
const metadata = {kind: 'function', signature: '[value]', documentation: 'Return the next value.', source: 'client.mjs'};
const options = {modules: {[specifier]: host}, moduleMetadata: {[specifier]: {useState: metadata}}};

async function checkAsync(vm, evaluate) {
  for (const name of ['async-arg-vector', 'async-mixed-arities', 'async-list'])
    await assert.rejects(evaluate(name), /async/iu, name);
  await assert.rejects(evaluate('async-await-arity'), /await/iu);
  await assert.rejects(evaluate('await-outside'), /agent/iu);
  assert.equal(await evaluate('js-await-core'), '[42 42 42 2 true true]');
  await evaluate('async-definitions');
  assert.equal(await evaluate('async-text'), '["invalid" "😀" 1 128512]');
  assert.equal(await evaluate('async-interop'), '[40 42 43 44 45 46 42 43 46 10 42]');
  assert.equal(await evaluate('promise-chain'), '[43 true]');
  assert.equal(await evaluate('async-errors'), '[42 [true "clean"] true 43]');
  assert.equal(await evaluate('async-scope'), '[42 41 43]');

  const get = name => vm.clojureFunction('sample.logic/' + name);
  const add = get('plus-two'), method = get('add-offset');
  const events = [];
  const started = get('mark-start')(x => events.push(x), 42);
  assert.deepEqual(events, ['start']);
  assert.equal(await started, 42);
  assert.deepEqual(events, ['start', 'finish']);

  // Resolve the receiver and method once, even across a suspended argument.
  const order = [], target = {
    get add() {
      order.push('get');
      return function (n) { order.push('call'); return this === target ? n + 2 : -1; };
    },
  };
  const result = await get('ordered-call')({
    get target() { order.push('receiver'); return target; },
    argument() {
      order.push('argument');
      Object.defineProperty(target, 'add', {value: () => -2});
      return Promise.resolve(40);
    },
  });
  assert.equal(result, 42);
  assert.deepEqual(order, ['receiver', 'get', 'argument', 'call']);

  const p = add(38), q = add(38);
  assert.ok(p instanceof Promise && q instanceof Promise && p !== q);
  assert.deepEqual(await Promise.all([p.then(add), q.then(add)]), [42, 42]);
  const gate = Promise.withResolvers(), joined = Promise.withResolvers();
  let waiting = 0;
  const value = {then(resolve) {
    if (++waiting === 2) joined.resolve();
    gate.promise.then(resolve);
  }};
  const a = method.call({offset: 2}, value);
  const b = method.call({offset: 3}, value);
  await joined.promise;
  gate.resolve(40);
  assert.deepEqual(await Promise.all([a, b]), [42, 43]);

  const reason = new TypeError('expected rejection');
  const rejected = get('reject-with')(reason);
  assert.ok(rejected instanceof Promise);
  await assert.rejects(rejected, error => error === reason);
  // Returning a promise inside try adopts its outcome outside that catch.
  const passed = get('pass-through')(rejected);
  await assert.rejects(passed, error => error === reason);
  const echo = get('pass-through');
  for (const text of ['😀'[0], '😀'[1], 'a\ud800b']) {
    await assert.rejects(vm.evaluateClojure('"' + text + '"'), /surrogate/iu);
    await assert.rejects(async () => echo(text), /surrogate/iu);
    assert.equal(await echo('😀'), '😀');
  }
  assert.equal(await Promise.resolve(40).then(add), 42);
}

// Completion should not pick up a sibling package from node_modules, or
// a missing project dependency which Node could resolve from its parent.
async function prepareProject(root) {
  const project = join(root, 'app');
  for (const [dir, name] of [[project, 'local'], [project, 'sibling'], [root, 'parent']]) {
    const folder = join(dir, 'node_modules', '@sample', name);
    await mkdir(folder, {recursive: true});
    await writeFile(join(folder, 'package.json'), JSON.stringify({main: 'index.cjs'}));
    await copyFile(new URL('../../tests/fixtures/js-node-module.cjs', import.meta.url), join(folder, 'index.cjs'));
  }
  await writeFile(join(project, 'package.json'), JSON.stringify({
    dependencies: {'@sample/local': '1'}, optionalDependencies: {'@sample/parent': '1', '@sample/missing': '1'},
  }));
  return project;
}

async function checkEditor(vm, project) {
  vm.mountFile('/nrepl.wasm', await readFile(library));
  const sockets = new HostLoopback(vm, [editorPort]);
  globalThis.miricljExample = {
    call() {getters++;},
    get costly() {getters++; return {hidden: 42};},
    data: Object.create({inherited() {getters++;}}),
  };
  let peer;
  try {
    await vm.evaluateClojure(forms.start.replace('@PORT@', String(editorPort)));
    peer = await connect(editorPort);
    async function query(op, fields) {
      const replies = await peer.request({op, ns: 'sample.logic', ...fields});
      assert.ok(!replies.some(r => r.status?.includes('error')), JSON.stringify(replies));
      return replies.at(-1);
    }
    const result = await peer.request({op: 'eval', code: forms['js-await-repl']});
    assert.deepEqual(result.filter(r => 'value' in r).map(r => r.value), ['42'], JSON.stringify(result));
    assert.equal((await query('lookup', {sym: 'js-await'})).info.ns, 'clojure.core');
    for (const [prefix, name] of [['r/use', 'r/useState'], ['use', 'useState']]) {
      for (const op of ['completions', 'cider/complete']) {
        const {completions} = await query(op, {prefix, options: {'extra-metadata': ['docs', 'arglists']}});
        const candidate = completions.find(row => row.candidate === name);
        assert.equal(candidate?.ns, specifier, JSON.stringify(completions));
        assert.equal(candidate.type, 'function');
        assert.equal(candidate.doc, metadata.documentation);
        assert.equal(candidate.arglists, metadata.signature);
      }
      const {info} = await query('lookup', {sym: name});
      assert.equal(info.name, 'useState');
      assert.equal(info.ns, specifier);
      assert.equal(info.file, metadata.source);
      const help = await query('cider/info', {sym: name});
      assert.equal(help.doc, metadata.documentation);
      assert.equal(help['arglists-str'], metadata.signature);
      assert.equal((await query('cider/eldoc', {sym: name})).type, 'function');
    }
    assert.equal((await query('cider/resolve-alias', {alias: 'r'})).candidates[0].ns, specifier);
    const complete = async (prefix, context) =>
      (await query('cider/complete', {prefix, context})).completions.map(row => row.candidate);
    assert.ok((await complete('node:pa', forms.required)).includes('node:path'));
    assert.deepEqual(await complete('node:pa', forms.static), []);
    assert.deepEqual(await complete('@sample/', forms.static), [specifier]);
    assert.deepEqual(await complete('@sample/', forms.required), ['@sample/local', specifier]);
    const marker = join(project, 'node_modules', '@sample', 'local', 'initialized');
    await assert.rejects(stat(marker), {code: 'ENOENT'});
    const {completions} = await query('cider/complete', {prefix:'r/use', 'extra-metadata':['doc', 'arglists']});
    assert.equal(completions[0].doc, metadata.documentation);
    assert.equal(completions[0].arglists, metadata.signature);
    assert.equal((await query('cider/info', {sym:'greeting'})).name, 'default');
    assert.deepEqual(await complete('.use', forms['alias-method']), ['.useState']);
    assert.deepEqual(await complete('.use', forms['hidden-alias']), []);
    assert.deepEqual(await complete('.read', forms.constructor), ['.readValue']);
    assert.deepEqual(await complete('.read', forms['local-constructor']), ['.readValue']);
    assert.deepEqual(await complete('.read', forms['hidden-constructor']), []);
    assert.deepEqual(await complete('.-hid', forms['alias-accessor']), []);
    assert.deepEqual(await complete('.-co', forms.global), ['.-constructor', '.-costly']);
    await vm.evaluateClojure(forms.root);
    assert.deepEqual(await complete('.cal', forms.stored), ['.call']);
    assert.deepEqual(await complete('.cal', forms['if-outer']), ['.call']);
    for (const name of ['shadowed', 'destructured', 'multi-arity', 'local-function',
      'if-shadowed', 'hidden-this', 'hidden-exception', 'loop-local'])
      assert.deepEqual(await complete('.cal', forms[name]), [], name);
    assert.deepEqual(await complete('.toUpper', forms.hint), ['.toUpperCase']);
    await vm.evaluateClojure(forms.release);
    assert.deepEqual(await complete('.cal', forms.stored), []);
    assert.deepEqual(await complete('.inh', forms.field), ['.inherited']);
    assert.deepEqual(await complete('.inh', forms.chained), ['.inherited']);
    assert.deepEqual(await complete('js/miricljExample.data.inh', ''), ['js/miricljExample.data.inherited']);
    assert.equal((await query('cider/info', {sym:'js/miricljExample.costly'}))['js-kind'], 'unknown');
    assert.deepEqual(await complete('js/miricljExample.costly.h', ''), []);
    for (const context of [forms['side-effect'], forms.malicious, forms['malformed-context']])
      assert.deepEqual(await complete('.ma', context), []);
    assert.ok((await query('cider/complete', {prefix: 'r/C'})).completions.some(row => row.candidate === 'r/Case'));
    assert.ok(!(await query('cider/complete', {prefix: 'r/C'})).completions.some(row => row.candidate === 'r/case'));
    assert.equal((await query('cider/info', {sym: 'r/costly'}))['js-kind'], 'unknown');
    assert.equal((await query('cider/info', {sym: 'r/missingValue'}))['js-kind'], 'undefined');
    assert.ok((await query('cider/info', {sym: 'r/absent'})).status.includes('no-info'));
    const undocumented = await query('cider/info', {sym: 'r/notify'});
    assert.equal(undocumented.name, 'notify');
    assert.equal(undocumented.doc, undefined);
    assert.equal(undocumented['arglists-str'], undefined);
    assert.equal((await vm.evaluateClojure(forms.installed)).value, '[42 0]');
    await stat(marker);
    assert.deepEqual(await complete('@sample/', forms.static), ['@sample/local', specifier]);
    assert.equal((await query('cider/info', {sym: 'installed/double'}))['js-kind'], 'unknown');
    assert.equal((await vm.evaluateClojure(forms.installed)).value, '[42 0]');
    await vm.evaluateClojure(forms.stop);
  } finally {peer?.close(); sockets.close(); delete globalThis.miricljExample;}
}

const root = await mkdtemp(join(tmpdir(), 'miriclj-completion-'));
let vm, saved;
try {
  const project = await prepareProject(root);
  vm = await loadMiricl(image, {...options, moduleDirectory: project});
  const discover = vm.clojureFunction('miriclj.internal/javascript-modules');
  assert.throws(() => discover(forms.incomplete, 'broken.clj'), /[Mm]alformed namespace require/u);
  assert.deepEqual(discover(forms.discovery, 'a file.cljc'), ['react', 'react-dom/client', './local.mjs']);
  assert.equal(vm.clojureNamespace, 'user');
  for (const mode of ['hir', 'native']) {
    const evaluate = async name => (await vm.evaluateClojure(forms[name], {mode, file: 'module.clj'})).value;
    await assert.rejects(evaluate('malformed'), /referred name/iu);
    await assert.rejects(evaluate('empty-module'), /malformed namespace require/iu);
    await assert.rejects(evaluate('incomplete'), /malformed namespace require/iu);
    await assert.rejects(evaluate('qualified'), /unqualified referred name/iu);
    await assert.rejects(evaluate('reserved'), /alias other than js/iu);
    await assert.rejects(evaluate('duplicate'), /duplicate JavaScript require option/iu);
    await assert.rejects(evaluate('missing-module'), /@sample\/tools\/absent.*--prepare-deps/iu);
    await assert.rejects(evaluate('missing-refer'), /@sample\/tools\/client.*absent/iu);
    assert.notEqual(vm.clojureNamespace, 'missing');
    await evaluate('definitions');
    await assert.rejects(evaluate('missing-export'), /@sample\/tools\/client.*absent/iu);
    assert.equal(await evaluate('invalid-arguments'), '[true true true]');
    assert.match(await evaluate('interop'), /^\[true(?: true)*\]$/u);
    await checkAsync(vm, evaluate);
    assert.equal(await evaluate('explicit'), '[true true true]');
    assert.equal(await evaluate('malformed-subclass'), '[true true true true true]');
    assert.equal(await evaluate('subclass'), '[true true true true true true true true true]');
    assert.equal(await evaluate('receivers'), '[true true true true true true true true true]');
    const listener = vm.clojureFunction('sample.logic/active-receiver');
    assert.equal(listener.call({id: 42}, 1), 42);
    assert.equal(listener(1), 1);
    assert.equal(listener, vm.clojureFunction('sample.logic/active-receiver'));
    assert.equal(await evaluate('exceptions'), '[true true true true true true true true true true]');
    await evaluate('release-class');
    assert.equal(await evaluate('observe'), '[[4 4 13 7] 4]');
    const previous = host.useState;
    host.useState = n => n * 2;
    host.number = 12;
    assert.equal(await evaluate('observe'), '[[6 6 13 12] 6]');
    host.useState = previous;
    host.number = 7;
  }
  await checkEditor(vm, project);
  assert.equal(getters, 0);
  assert.equal((await vm.evaluateClojure(forms.available)).value, '[true false]');
  assert.equal((await vm.evaluateClojure(forms.getter)).value, '"observed"');
  assert.equal(getters, 1);
  saved = vm.saveImage();
} finally {
  vm?.close();
  await rm(root, {recursive: true, force: true});
}

host.number = 21;
host.useState = n => n * 3;
await assert.rejects(loadMiricl(saved, {modules: {miriclj: {}}}), /Conflicting JavaScript module miriclj/u);
const restored = await loadMiricl(saved, options);
try {
  assert.equal((await restored.evaluateClojure(forms.observe)).value, '[[9 9 13 21] 9]');
  assert.equal(restored.clojureFunction('sample.logic/active-receiver').call({id: 8}, 1), 8);
  assert.equal(await Promise.resolve(40).then(restored.clojureFunction('sample.logic/plus-two')), 42);
  assert.equal((await restored.evaluateClojure(forms['js-await-repl'])).value, '42');
  assert.equal(getters, 1);
  await assert.rejects(restored.evaluateClojure(forms.unavailable), /node:miriclj-missing/iu);
  await assert.rejects(restored.evaluateClojure(forms['malformed-default']), /referred name/iu);
  assert.equal((await restored.evaluateClojure(forms.available)).value, '[true false]');
  assert.equal((await restored.evaluateClojure(forms.host)).value, '[:node true false false]');
  assert.equal((await restored.evaluateClojure(forms.node)).value, '[true true]');
  assert.equal((await restored.evaluateClojure(forms.available)).value, '[true true]');
  restored.mountFile('/test.js.gz', gzipSync(JSON.stringify([{
    standalone: true, code: 'export function answer() { return 42; }', modules: [['./test.mjs', ['answer']]],
  }])));
  assert.equal((await restored.evaluateClojure(forms.inspect)).value, '[["./test.mjs"] false]');
  assert.equal((await restored.evaluateClojure(forms.install)).value, '["./test.mjs"]');
  assert.equal((await restored.evaluateClojure(forms.answer)).value, '42');
  restored.mountFile('/test.mjs', await readFile(new URL('launcher-module.mjs', import.meta.url)));
  await assert.rejects(restored.loadModule('miriclj', '/test.mjs'), /Conflicting JavaScript module miriclj/u);
  assert.equal((await restored.evaluateClojure(forms['load-module'])).value, 'true');
  assert.equal((await restored.evaluateClojure(forms['use-module'])).value, '[42 8]');
} finally {restored.close();}
console.log('miriclj module discovery, live imports, interop, nREPL, CIDER and restored bindings passed.');
