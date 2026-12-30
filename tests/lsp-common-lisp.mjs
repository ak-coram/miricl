import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {loadMiricl} from '../scripts/miricl-loader.mjs';
import {withSession} from './lsp-session.mjs';
import analysis from './lsp-cl-analysis.mjs';
import clauses from './lsp-cl-clauses.mjs';
import completion from './lsp-cl-completion.mjs';
import indent from './lsp-cl-indent.mjs';
import project, {testLiveDefinitions} from './lsp-cl-project.mjs';
import resolution, {assertWarnings} from './lsp-cl-resolution.mjs';
import rules from './lsp-cl-rules.mjs';
import callCompletion from './lsp-cl-call-completion.mjs';
import objects from './lsp-cl-objects.mjs';
import packages from './lsp-cl-packages.mjs';
import syntaxCompletion from './lsp-cl-syntax-completion.mjs';
import references from './lsp-cl-references.mjs';

const [directory = '.'] = process.argv.slice(2);
const image = readFileSync(directory + '/miricl.wasm');
const lsp = readFileSync(directory + '/miricl-lsp.wasm');
const connect = readFileSync(new URL('../repl/connect.lisp', import.meta.url), 'utf8');
const run = (encoding, push, test) => withSession(loadMiricl, image, lsp, connect, encoding, push, test);

await testLiveDefinitions(directory + '/miricl.wasm', directory + '/miricl-lsp.wasm');

await run('utf-16', false, async client => {
  assert.equal(client.capabilities.diagnosticProvider.interFileDependencies, true);
  await references(client);
  await resolution(client);
  await analysis(client);
  await rules(client);
  await callCompletion(client);
  await objects(client);
  await packages(client);
  await syntaxCompletion(client);
  await clauses(client);
  await completion(client);
  await project(client);
  await indent(client);
  const uri = 'file:///priorities.lisp', textDocument = {uri};
  const source = '(loop for i dow)\n' + '(car)\n'.repeat(300);
  client.open(uri, source);
  client.send('textDocument/diagnostic', {textDocument}, 9000);
  client.send('textDocument/completion', {textDocument, position: {line: 0, character: 15}}, 9001);
  const completionReply = await client.receive();
  assert.equal(completionReply.id, 9001);
  assert(completionReply.result.items.some(item => item.label === 'downfrom'));
  const diagnosticReply = await client.receive();
  assert.equal(diagnosticReply.id, 9000);
  assert.equal(diagnosticReply.result.items.filter(item => item.code === 'invalid-arity').length, 300);
  client.close(uri);
  console.log('Common Lisp lexical scope, calls, clauses and project metadata passed.');
});

const caller = 'file:///caller.lisp', provider = 'file:///provider.lisp';
const declaration = 'file:///package.lisp', conflict = 'file:///duplicate.lisp';
const ranges = (first, last = first) => ({
  start: {line: first, character: 0}, end: {line: last, character: 0},
});
const arities = items => items.filter(item => item.code === 'invalid-arity').map(item => item.range.start.line);
const state = readFileSync(new URL('./lsp/state.lisp', import.meta.url), 'utf8').split(/^;;; [a-z]+$/m);
const header = '(defpackage :utilities (:use :cl) (:export :convert :|Case|))';
const helper = '(in-package :utilities)\n(defun convert (x) x)';

async function exercise(client) {
  const {open, change, close, pull, request, send, vm, capabilities} = client;
  await references(client);
  await indent(client);
  await clauses(client);
  await completion(client);
  open(caller, `(defpackage :caller (:use :cl) (:local-nicknames (:u :utilities)))
(in-package :caller)
(u:convert)
(utilities::convert)
(u:|Case| 1)
(u:case 1)
(cl:cons 1)
(cons 1 2)
(unknown (cl:cons))
(let ((convert 23)) (u:convert convert))`);
  let expect = async lines => assert.deepEqual(arities(await pull(caller)), lines);
  await expect([6]);
  open(declaration, header);
  await expect([6]);
  open(provider, helper);
  await expect([2, 3, 6]);
  const nicknames = 'file:///package-users.lisp', consumer = 'file:///use.lisp';
  open(nicknames, '(defpackage :client (:use :cl :utilities) (:local-nicknames (:util :utilities)))');
  open(consumer, '(in-package :client)\n(conve)\n(util:conve)');
  for (const [line, character, label] of [[1, 6, 'convert'], [2, 11, 'util:convert']]) {
    const result = await request('textDocument/completion', {
      textDocument: {uri: consumer}, position: {line, character},
    });
    assert(result.items.some(x => x.label === label), label);
  }
  close(consumer);
  close(nicknames);
  open(conflict, '(in-package :utilities) (defun |Case| () nil)');
  await expect([2, 3, 4, 6]);
  change(conflict, '(in-package :utilities) (defun convert () nil)', 2);
  await expect([6]);
  close(conflict);
  await expect([2, 3, 6]);
  change(provider, helper + '(', 2);
  await expect([6]);
  change(provider, helper.replace('(x)', '(&optional x)'), 3);
  await expect([6]);
  change(provider, helper, 4);
  change(provider, '', 3); // stale
  await expect([2, 3, 6]);
  change(declaration, '(defpackage :utilities (:use :cl))', 2);
  await expect([3, 6]);
  close(provider);
  await expect([6]);
  close(declaration);

  let version = 1;
  async function replace(text) {
    change(caller, text, ++version);
    return pull(caller);
  }
  assert.deepEqual(await replace(`(defpackage :custom (:use :cl) (:shadow :format :loop :car))
(in-package :custom)
(format nil "~S")
(loop for x in)
(car)
(quote (cl:car))
#| (cl:car) #| (format nil "~A") |# |#
#.(error "never run")
#?(cl:car)
(cl:car)`), []);
  assert.deepEqual(await replace('(named-readtables:in-readtable :dsl)\n(format nil "~A")'), []);
  assert.deepEqual(await replace('(named-readtables:in-readtable :dsl)\n!( a ]'), []);
  assert.deepEqual(await replace('(setf *read-base* 16)\n(1+ "opaque")'), []);
  assert.deepEqual(await replace(`(in-package #+build-a :a #+build-b :b)
(define-condition #+build-a a #+build-b b (error) ())`), []);
  const inheritedDefinition = await replace(`(defpackage :signals (:use :cl))
(in-package :signals)
(defun listen (x y) (list x y))
(listen 1 2)
(cl:listen 1 2)`);
  assert.deepEqual(arities(inheritedDefinition), [4]);
  const redefinitions = items => items.filter(x => x.code === 'standard-function-redefinition')
    .map(x => x.range.start.line);
  assert.deepEqual(redefinitions(inheritedDefinition), [2]);
  assert.deepEqual(redefinitions(await replace(`(defpackage :signals (:use :cl) (:shadow :listen))
(in-package :signals)
(defun listen (x) x)
(defun cl:listen (x) x)
(defmethod print-object ((x widget) stream) (print x stream))`)), [3]);
  assert.deepEqual(await replace(`(defpackage :signals (:use))
(in-package :signals)
(cl:defun listen (x) x)`), []);
  assert.deepEqual((await replace('('.repeat(110) + '1' + ')'.repeat(110))).map(x => x.severity), [3]);
  assert.deepEqual(arities(await replace('(cl:cons)')), [0]);
  assert.deepEqual(await replace('(set-macro-character #\\! (function custom))\n(cons)'), []);
  const localFormat = '(defpackage :mine (:use)) (in-package :mine) (format cl:nil "~A")';
  assertWarnings(localFormat, await replace(localFormat), ['undefined-function', 'format']);
  assert.deepEqual(arities(await replace(`(defpackage :mine (:use) (:import-from :cl :car))
(in-package :mine)
(car)`)), [2]);

  // Compare reused offsets with a fresh scan after moving a long suffix.
  const body = '(defun convert (x) x)\r\n' + '(convert 0)\r\n'.repeat(650);
  const original = body + '(list "🎵" (convert))\r\n';
  const initial = await replace(original);
  assert.deepEqual(arities(initial), [651]);
  assert.deepEqual(await pull(caller), initial);
  change(caller, '; heading\r\n', ++version, ranges(0));
  const shifted = await pull(caller);
  assert.deepEqual(arities(shifted), [652]);
  assert.deepEqual(await replace('; heading\r\n' + original), shifted);
  change(caller, '', ++version, ranges(0, 1));
  assert.deepEqual(await pull(caller), initial);
  change(caller, '(defun convert (&optional x) x)\r\n', ++version, ranges(0, 1));
  assert.deepEqual(await pull(caller), []);
  change(caller, '(defun convert (x) x)\r\n', ++version, ranges(0, 1));
  change(caller, '#|', ++version, ranges(200));
  const broken = await pull(caller);
  assert(broken.some(x => x.severity === 1 && x.range.start.line === 200));
  assert(!broken.some(x => x.code === 'invalid-arity'));
  change(caller, '|#', ++version, ranges(600));
  assert.deepEqual(await pull(caller), initial);
  send('textDocument/didChange', {textDocument: {uri: caller, version: ++version}, contentChanges: [
    {range: ranges(0), text: '(defpackage :masked (:use :cl) (:shadow :convert))\n'},
    {range: ranges(651), text: '(in-package :masked)\n'},
  ]});
  assert.deepEqual(await pull(caller), []);

  const evaluate = n => vm.evaluateAsync(state[n], {source: '/lsp-state.lisp', eof: true});
  await evaluate(1);
  assert.deepEqual(arities(await replace('(lsp-redefined)')), [0]);
  await evaluate(2);
  await expect([]);
  await replace('#+lsp-experiment (cons)\n#-lsp-experiment (list)');
  await expect([]);
  await evaluate(3);
  await expect([0]);
  await evaluate(4);
  await expect([]);
  close(caller);
  console.log(capabilities.positionEncoding, 'incremental diagnostics, reader changes and cross-file calls passed.');
}

for (const encoding of ['utf-8', 'utf-32']) await run(encoding, false, exercise);

await run('utf-16', true, async ({open, change, close, receive, request}) => {
  async function published(uri, version, lines) {
    const msg = await receive();
    assert.equal(msg.method, 'textDocument/publishDiagnostics');
    assert.equal(msg.params.uri, uri);
    assert.equal(msg.params.version, version);
    assert.deepEqual(arities(msg.params.diagnostics), lines);
  }
  open(caller, '(convert)');
  await published(caller, 1, []);
  open(provider, '(defun convert (x) x)');
  await published(provider, 1, []);
  await published(caller, 1, [0]);
  change(provider, '(defun convert (x) (list x))', 2);
  await published(provider, 2, []);
  change(provider, '(', 3);
  change(provider, '(defun convert () nil)', 4);
  const symbols = await request('textDocument/documentSymbol', {textDocument: {uri: provider}});
  assert(symbols.some(item => item.name === 'convert'));
  await published(provider, 4, []);
  await published(caller, 1, []);
  change(provider, '(defun convert (x) x)', 5);
  close(provider);
  await published(provider, undefined, []);
  close(caller);
  await published(caller, undefined, []);
  console.log('Versioned push, coalescing, dependencies and close passed.');
});
