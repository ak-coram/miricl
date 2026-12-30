import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {gzipSync} from 'node:zlib';
import {withProjectFiles} from './lsp-session.mjs';

export async function testLiveDefinitions(image, library) {
  const [, provider, caller, load, stripped] = readFileSync(new URL('./lsp/cl-live.lisp', import.meta.url), 'utf8')
    .split(/^;;; [a-z]+\r?\n/mu);
  const file = 'live #1 %.lisp';
  await withProjectFiles(image, library, ['.lisp'], {[file]: provider}, async ({vm, open, close, request}, url) => {
    const textDocument = {uri: url('caller.lisp')}, uri = url(file);
    const mount = text => vm.mountFile('/' + file, new TextEncoder().encode(text));
    const symbols = () => request('workspace/symbol', {query: 'lsp-live'});
    const target = (line = 0) => request('textDocument/definition', {
      textDocument, position: {line, character: caller.split('\n')[line].indexOf('lsp-live')},
    });
    const declaration = (line, offset = 0) => {
      const source = provider.split('\n')[line], start = source.indexOf('lsp-live');
      const end = source.indexOf(line === 2 ? ')' : ' ', start);
      return [{uri, range: {start: {line: line + offset, character: start},
        end: {line: line + offset, character: end}}}];
    };
    open(textDocument.uri, caller);
    mount(provider);
    assert.deepEqual(await symbols(), []);
    assert.equal(await target(), null);
    await vm.evaluateAsync(load, {eof: true});
    for (let line = 0; line < 3; line++)
      assert.deepEqual(await target(line), declaration(line + 1));
    assert.deepEqual(await symbols(), []);

    // Reread only the file named by this live definition. Never execute it,
    // trust stale coordinates or retain declarations after a lookup.
    mount('(error "Never load this revision.")\n' + provider);
    assert.deepEqual(await target(), declaration(1, 1));
    for (const text of [provider.replace('lsp-live-cell', 'removed'), provider + provider,
      provider + '(', '(defun lsp-live-cell)', '#?(custom)\n' + provider]) {
      mount(text);
      assert.equal(await target(), null, text);
    }
    mount(provider);
    open(uri, '');
    assert.equal(await target(), null);
    close(uri);
    assert.deepEqual(await target(), declaration(1));
    await vm.evaluateAsync(stripped, {eof: true});
    assert.equal(await target(), null);
    assert.deepEqual(await target(1), declaration(2));
  });
  console.log('Common Lisp live definitions verified on Node and browser mounts.');
}

export default async function project({open, change, close, pull, request, send, vm}) {
  const uri = 'file:///project-client.lisp', asd = 'file:///tools.asd';
  let version = 1;
  open(uri, '');
  async function complete(input) {
    const character = input.indexOf('|');
    change(uri, input.replace('|', ''), ++version);
    const result = await request('textDocument/completion', {
      textDocument: {uri}, position: {line: 0, character},
    });
    return result?.items ?? [];
  }
  async function offers(input, name) {
    const candidates = await complete(input);
    return candidates.find(item => item.label === name);
  }

  open(asd, `(asdf:defsystem #:tools
  :class "miricl-asdf:system"
  :depends-on ((:feature :demo (:version "unknown")) (:require))
  :npm-depends-on (("" "^3"))
  :js-build-tools ("missing-version"))`);
  const errors = await pull(asd);
  assert(errors.some(x => x.code === 'asdf-dependency' && x.range.start.line === 2));
  assert(errors.some(x => x.code === 'asdf-js-dependency' && x.range.start.line === 3));
  assert(errors.some(x => x.code === 'asdf-js-dependency' && x.range.start.line === 4));
  change(asd, `(asdf:defsystem #:tools
  :class "miricl-asdf:system"
  :depends-on ((:feature :demo (:version "unknown" "2")) (:require "asdf"))
  :npm-depends-on (("stream-kit" "^3") ("local-kit" :private t))
  :js-build-tools (("compiler" "2")))
(unrelated:defsystem "unknown" :depends-on "custom")
(asdf:defsystem "extra" :depends-on ((:version #.(error "never read"))))`, 2);
  assert(!(await pull(asd)).some(x => x.code?.startsWith('asdf-')));
  assert(await offers('(asdf:load-system "too|")', 'tools'));
  assert(await offers('(asdf:defsystem "child" :depends-on ("too|"))', 'tools'));
  assert(await offers('(asdf:defsystem "child" :depends-on ((:version "too|" "1")))', 'tools'));
  assert(!await offers('(asdf:defsystem "child" :depends-on ((:version "name" "too|")))', 'tools'));
  assert(await offers('(js:module "stream-|")', 'stream-kit'));
  assert(!await offers('(js:module "local-|")', 'local-kit'));
  assert(await offers('(js:module "local-|" :system :tools)', 'local-kit'));
  assert(await offers('(js:module "local-kit" :system "too|")', 'tools'));
  assert(await offers('(js:module "work|")', 'worksheet'));
  assert((await offers('(js:module "work|', 'worksheet')).textEdit.newText.endsWith('"'));
  const access = '(js:module-export "worksheet" "li|st-no")';
  const entry = await offers(access, 'listen');
  assert(entry);
  assert.equal(entry.textEdit.newText, 'listen');
  assert.equal(entry.textEdit.range.start.character, access.indexOf('li|'));
  assert.equal(entry.textEdit.range.end.character, access.lastIndexOf('"') - 1);
  assert(await offers('(js:define-import emit ("worksheet" "se|") (:string) :void :module t)', 'send'));
  for (const op of ['property', 'ref', 'invoke', 'start-invoke', 'await-invoke'])
    assert(await offers(`(js:${op} (js:module "worksheet") "se|")`, 'send'), op);
  assert(await offers('(let ((api (js:require-module "worksheet"))) (js:invoke api "se|"))', 'send'));
  assert(await offers('(let ((api (js:module "worksheet")) (x 1)) (js:ref api "li|"))', 'listen'));
  assert(await offers('(let* ((x 1) (api (js:module "worksheet"))) (js:ref api "li|"))', 'listen'));
  assert(!await offers('(let* ((api (js:module "worksheet")) (x (setq api nil))) (js:ref api "li|"))', 'listen'));
  assert(!await offers('(let ((api (js:module "worksheet"))) (setq api other) (js:invoke api "se|"))', 'send'));
  assert(!await offers('(js:ref (js:module "worksheet") "api" "se|")', 'send'));
  assert(!await offers('(js:invoke (js:module "worksheet" :system dynamic) "se|")', 'send'));
  assert(await offers('(js:describe-path "worksheet" "li|")', 'listen'));
  assert(!await offers('(js:define-import emit ("worksheet" "se|") (:string) :void)', 'send'));
  assert(!await offers("'" + access, 'listen'));
  assert(!await offers('(js:module-export "worksheet" "li|" :system dynamic)', 'listen'));
  assert(!await offers('(js:module-export "absent" "li|")', 'listen'));
  assert(!await offers('(custom:module-export "worksheet" "li|")', 'listen'));
  const [, define, rebind, clear] = readFileSync(new URL('./lsp/module-variables.lisp', import.meta.url), 'utf8')
    .split(/^;;; [a-z]+$/m);
  const call = '(js:invoke *api* "se|")';
  assert(!await offers(call, 'send'));
  await vm.evaluateAsync(define, {eof: true});
  assert(await offers(call, 'send'));
  assert(await offers('(js:property cl-user::*api* "li|")', 'listen'));
  assert(await offers('(let ((*api* (js:module "other-api"))) (js:ref *api* "tri|"))', 'trigger'));
  assert(!await offers('(let ((*api* unknown)) (js:invoke *api* "se|"))', 'send'));
  assert(!await offers('(defun test (*api*) (js:invoke *api* "se|"))', 'send'));
  await vm.evaluateAsync(rebind, {eof: true});
  assert(!await offers(call, 'send'));
  assert(await offers('(js:property *api* "tri|")', 'trigger'));
  await vm.evaluateAsync(clear, {eof: true});
  assert(!await offers('(js:property *api* "tri|")', 'trigger'));
  change(asd, '(asdf:defsystem "tools-next")', 3);
  assert(!await offers('(js:module "stream-|")', 'stream-kit'));
  assert(await offers('(asdf:load-system "tools-|")', 'tools-next'));
  close(asd);
  assert(!await offers('(asdf:load-system "tools-|")', 'tools-next'));

  const [, diagnostics, live, select, reset] = readFileSync(new URL('./lsp/cl-project.lisp', import.meta.url), 'utf8')
    .split(/^;;; [a-z]+$/m);
  change(uri, diagnostics, ++version);
  const lines = diagnostics.split('\n'), expected = new Map();
  for (const [line, text] of lines.entries()) {
    const marker = text.match(/ ; (\S+) (.+)$/u);
    if (marker) expected.set(line, marker.slice(1));
  }
  for (const {code, range: {start, end}} of await pull(uri)) {
    if (!code?.startsWith('asdf-') && code !== 'js-missing-export') continue;
    const text = lines[start.line];
    assert.equal(end.line, start.line, text);
    assert.deepEqual([code, text.slice(start.character, end.character)], expected.get(start.line), text);
    expected.delete(start.line);
  }
  assert.ok(!expected.size, JSON.stringify([...expected.keys()].map(line => lines[line])));

  // Keep the text unchanged. Registration can turn unknown into a known
  // empty export set, and a second system can make the public name ambiguous.
  change(uri, live, ++version);
  async function checkExports(...scopes) {
    const findings = (await pull(uri)).filter(x => x.code === 'js-missing-export');
    const wanted = live.split('\n').flatMap((text, line) => scopes.includes(text.split(' ; ')[1]) ? [line] : []);
    assert.deepEqual(findings.map(x => x.range.start.line), wanted);
  }
  async function register(system, code) {
    const path = '/lsp-' + system + '.gz';
    const graph = {system, standalone: true, code, modules: [['lsp-live', []]]};
    vm.mountFile(path, gzipSync(JSON.stringify([graph])));
    await vm.loadModuleBundle(path);
  }
  await checkExports();
  await register('app', 'export {};');
  await checkExports('default', 'public', 'app');
  await register('other', 'export const x = 1;');
  await checkExports('app');
  await vm.evaluateAsync(select, {eof: true});
  await checkExports('default', 'app');
  await vm.evaluateAsync(reset, {eof: true});
  await checkExports('app');

  // Use only the recorded guest path. Disk, unsaved text and the live
  // definition intentionally have different lambda lists.
  const [, loaded, saved, stripped, replacement] = readFileSync(new URL('./lsp/project-provider.lisp', import.meta.url), 'utf8')
    .split(/^;;; [a-z]+$/m);
  const path = '/project-provider.lisp', provider = 'file://' + path;
  change(uri, '(lsp-project-transform 1)', ++version);
  const mismatch = async () => (await pull(uri)).some(x => x.code === 'invalid-arity');
  // Without a project mapper, an escape or fragment in an editor URI
  // cannot identify a file that literally contains those characters.
  for (const source of ['/literal%20name.lisp', '/literal#fragment.lisp']) {
    await vm.evaluateAsync(loaded, {source, eof: true});
    vm.mountFile(source, new TextEncoder().encode(saved));
    const alias = 'file://' + source;
    open(alias, '');
    assert(await mismatch(), alias);
    close(alias);
  }
  await vm.evaluateAsync(loaded, {source: path, eof: true});
  vm.mountFile(path, new TextEncoder().encode(saved));
  assert(await mismatch());
  open(provider, loaded);
  assert(!await mismatch());
  change(provider, '(defun elsewhere () 1)', 2);
  change(uri, '(lsp-project-transform 1 2 3)', ++version);
  assert(!await mismatch());
  assert.equal(await request('textDocument/hover', {
    textDocument: {uri}, position: {line: 0, character: 6},
  }), null);
  close(provider);
  change(uri, '(lsp-project-transform 1)', ++version);
  assert(await mismatch());
  function save(source) {
    vm.mountFile(path, new TextEncoder().encode(source));
    send('textDocument/didSave', {textDocument: {uri: provider}});
  }
  save(loaded);
  assert(!await mismatch());
  change(uri, '(lsp-project-transform 1 2)', ++version);
  assert(await mismatch());
  save('(defun renamed (x) x)');
  assert(!await mismatch());
  save('#?(custom)\n' + loaded);
  assert(!await mismatch());
  save(loaded);
  assert(await mismatch());
  open(provider, loaded);
  assert(await mismatch());
  const signature = () => request('textDocument/signatureHelp', {
    textDocument: {uri}, position: {line: 0, character: 24},
  });
  assert((await signature()).signatures[0].label.includes('value'));
  await vm.evaluateAsync(stripped, {eof: true});
  assert(!await mismatch());
  assert.equal(await signature(), null);
  assert.equal(await request('textDocument/definition', {
    textDocument: {uri}, position: {line: 0, character: 6},
  }), null);
  close(provider);
  assert(!await mismatch());
  await vm.evaluateAsync(replacement, {eof: true});
  assert(await mismatch());
  assert((await signature()).signatures[0].label.includes('a b c'));
  await vm.evaluateAsync(loaded, {source: path, eof: true});
  assert(await mismatch());
  await vm.evaluateAsync(stripped, {eof: true});
  assert(!await mismatch());
  close(uri);
}
