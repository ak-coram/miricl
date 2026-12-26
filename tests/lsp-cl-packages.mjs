import assert from 'node:assert/strict';

export default async function({open, change, close, pull, request, capabilities}) {
  const uri = 'file:///package-client.lisp', provider = 'file:///package-provider.lisp';
  const width = text => capabilities.positionEncoding === 'utf-8' ? Buffer.byteLength(text)
    : capabilities.positionEncoding === 'utf-32' ? [...text].length : text.length;
  let version = 1;
  open(uri, '(defpackage :client (:intern :bar) (:export #:bar))');
  const conflicts = async () => (await pull(uri)).filter(x => x.code === 'conflicting-package-symbol');
  assert.equal((await conflicts()).length, 1);
  change(uri, '(defpackage :client (:shadow :bar) (:export #:bar))', ++version);
  assert.deepEqual(await conflicts(), []);

  async function check(input, labels, absent = [], kind) {
    const character = width(input.slice(0, input.indexOf('^')));
    change(uri, input.replace('^', ''), ++version);
    const response = await request('textDocument/completion', {
      textDocument: {uri}, position: {line: 0, character},
    });
    const items = response?.items.filter(item => !kind || item.kind === kind) ?? [];
    for (const name of absent) assert(!items.some(x => x.label === name), input + ' excludes ' + name);
    return labels.map(name => {
      const item = items.find(x => x.label === name);
      assert(item, input + ' needs ' + name);
      return item;
    });
  }
  await check('(defpackage #:client (:im^))', [':import-from'], [], 14);
  await check('(defpackage #:client (:size 10) (:^))', [':use', ':local-nicknames'], [':size']);
  await check('(cl:defpackage #:client (:use #:comm^', ['#:common-lisp']);
  await check('(defpackage #:client (:local-nicknames (:l :CL^)))', [':CL']);
  await check('(defpackage #:client (:import-from :cl #:mapc^))', ['#:mapcar']);
  await check('(defpackage #:client (:shadowing-import-from :cl "CO^"))', ['CONS']);
  await check('(defpackage #:client (:use :cl) (:shadow :fin^))', [':find']);
  await check('(defpackage :client (:intern :find) (:shadow :fin^))', [':find-if'], [':find']);
  await check('(defpackage :client (:import-from :cl :car) (:export :ca^))', [':car']);
  await check('(cl:find-package "comm^")', ['COMMON-LISP']);
  await check('(find-symbol "MAPC^" :cl)', ['MAPCAR']);
  await check('(defpackage :other (:use :cl) (:shadow :defpackage)) (in-package :other) '
    + '(defpackage :client (:im^))', [], [':import-from'], 14);
  await check("'(defpackage :client (:im^))", [], [':import-from']);

  open(provider, '(defpackage #:lsp-provider (:nicknames :lsp-alt) (:use :cl)'
    + ' (:intern :private-name) (:export #:public #:|MiXeD| #:|app:read| #:|app"write|))'
    + ' (in-package :lsp-provider) (defun local-source () 1)');
  await check('(in-package #:lsp-pr^)', ['#:lsp-provider']);
  await check('(defpackage :client (:use :lsp-a^))', [':lsp-alt']);
  const prefix = '(defpackage :client (:documentation "🎵") (:import-from "';
  const [name] = await check(prefix + 'LSP-PR^old" :public))', ['LSP-PROVIDER']);
  assert.deepEqual(name.textEdit, {
    range: {start: {line: 0, character: width(prefix)}, end: {line: 0, character: width(prefix + 'LSP-PRold')}},
    newText: 'LSP-PROVIDER',
  });
  await check('(defpackage :client (:import-from :lsp-provider #:^))',
    ['#:public', '#:|MiXeD|', '#:private-name', '#:local-source']);
  await check('(defpackage :client (:import-from :lsp-alt #:pub^))', ['#:public']);
  await check('(defpackage :client (:import-from :lsp-alt #:|app:r^|))', ['#:|app:read|']);
  const [quoted] = await check('(defpackage :client (:import-from :lsp-alt "app\\"w^"))', ['app"write']);
  assert.equal(quoted.textEdit.newText, 'app\\"write');
  await check('(defpackage :lsp-provider (:export #:loc^))', ['#:local-source']);
  await check('(defpackage :client (:use :lsp-provider) (:shadow #:p^))', ['#:public'], ['#:private-name']);
  change(provider, '(defpackage #:lsp-provider (:export :replacement))', 2);
  await check('(defpackage :client (:import-from :lsp-provider :^))', [':replacement'], [':public']);
  close(provider);
  await check('(in-package #:lsp-pr^)', [], ['#:lsp-provider']);
  close(uri);
}
