import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
import {assertWarnings} from './lsp-cl-resolution.mjs';

export default async function objects({open, change, close, pull, request, vm}) {
  const uri = 'file:///object-client.lisp', provider = 'file:///classes.lisp';
  const [, source, replacement, live, rebound] = readFileSync(new URL('./lsp/classes.lisp', import.meta.url), 'utf8')
    .split(/^;;; [a-z]+$/m);
  let version = 1;
  open(provider, source);
  open(uri, '');
  async function complete(input, expected, absent = []) {
    const character = input.indexOf('^');
    change(uri, input.replace('^', ''), ++version);
    const result = await request('textDocument/completion', {
      textDocument: {uri}, position: {line: 0, character},
    });
    const names = result?.items.map(x => x.label) ?? [];
    for (const name of expected)
      assert(names.includes(name), input + ' needs ' + name + ' in ' + JSON.stringify(names.slice(0, 12)));
    for (const name of absent) assert(!names.includes(name), input + ' excludes ' + name);
    return result?.items ?? [];
  }
  await complete("(make-instance 'entry :^)", [':title', ':author', ':body', ':contents', ':status'], [':creator']);
  await complete("(make-instance (find-class 'entry) :title 1 :^)", [':contents'], [':title']);
  await complete("(let ((item (make-instance 'entry))) (reinitialize-instance item :au^))", [':author']);
  await complete("(error 'invalid-entry :re^)", [':reason']);
  await complete("(change-class object 'entry :co^)", [':contents']);
  const slots = await complete("(slot-value (make-instance 'entry) 'co^nt)", ['content']);
  assert.equal(slots[0].textEdit.newText, 'content');
  await complete("(slot-boundp (the entry instance) 'ti^)", ['title']);
  await complete("(slot-value *draft-entry* 'co^)", ['content']);
  await complete("(defun f () (slot-value *draft-entry* 'ti^))", ['title']);
  await complete("(defun f (*draft-entry*) (slot-value *draft-entry* 'co^))", [], ['content']);
  await complete("(defun f (item) (declare (type entry item)) (slot-value item 'cr^))", ['creator']);
  await complete("(defmethod f ((item entry)) (slot-value item 'co^))", ['content']);
  await complete("(let ((item (make-instance 'entry))) (slot-value item 'ti^))", ['title']);
  await complete("(let ((item (make-instance 'entry))) (let ((item unknown)) (slot-value item 'ti^)))", [], ['title']);
  await complete("(with-slots (ti^) (make-instance 'entry) nil)", ['title']);
  await complete("(with-slots ((value co^)) (make-instance 'entry) value)", ['content']);
  await complete("(with-accessors ((get entry-^)) (make-instance 'entry) get)", ['entry-content', 'entry-creator']);
  await complete("(with-accessors ((alias entry-creator)) item ali^)", ['alias']);
  await complete('(entry-^', ['entry-content', 'entry-creator']);
  await complete('(set-cre^', ['set-creator']);
  await complete('(new-contact :^)', [':name', ':phone', ':city']);
  await complete('#S(contact :ci^)', [':city']);
  await complete('(flet ((new-contact (&key other) other)) (new-contact :^))', [':other'], [':city']);
  await complete('(contact-field-^', ['contact-field-city', 'contact-field-phone', 'contact-field-name']);
  await complete('(dupl^', ['duplicate-it']);
  await complete('(unpacked-^', ['unpacked-slot']);
  await complete("(slot-value (contact-of 1) 'ph^)", ['phone']);
  const calls = "(new-contact :misspelled 1) (contact-of 42) (make-instance 'entry :extra 1)";
  change(uri, calls, ++version);
  assert.deepEqual((await pull(uri)).map(x => x.code), ['unknown-keyword']);
  change(provider, replacement, 2);
  assertWarnings(calls, await pull(uri),
    ['undefined-function', 'new-contact'], ['undefined-function', 'contact-of']);
  await complete("(make-instance 'entry :^)", [':other'], [':contents', ':title']);
  close(provider);
  await vm.evaluateAsync(live, {eof: true});
  await complete("(make-instance 'loaded-entry :or^)", [':origin']);
  await complete("(slot-value *loaded-entry* 'or^)", ['origin']);
  await complete("(slot-boundp *point* 'x^)", ['x']);
  await complete('(make-loaded-point :^)', [':x', ':y']);
  await vm.evaluateAsync(rebound, {eof: true});
  await complete("(slot-value *loaded-entry* '^)", ['x', 'y'], ['origin']);
  close(uri);
}
