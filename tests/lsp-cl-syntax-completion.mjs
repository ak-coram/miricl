import assert from 'node:assert/strict';

export default async function({open, change, close, request, capabilities}) {
  const uri = 'file:///syntax-completion.lisp';
  const width = text => capabilities.positionEncoding === 'utf-8' ? Buffer.byteLength(text)
    : capabilities.positionEncoding === 'utf-32' ? [...text].length : text.length;
  let version = 1;
  open(uri, '');
  async function check(input, expected, absent = []) {
    const character = width(input.slice(0, input.indexOf('^')));
    change(uri, input.replace('^', ''), ++version);
    const result = await request('textDocument/completion', {
      textDocument: {uri}, position: {line: 0, character},
    });
    const items = (result?.items ?? []).filter(item => item.kind === 14);
    const labels = items.map(item => item.label);
    for (const word of expected) assert(labels.includes(word), input + ' needs ' + word + ' in ' + labels);
    for (const word of absent) assert(!labels.includes(word), input + ' excludes ' + word);
    return items;
  }
  const head = '(cl:defclass entry () ((body :documentation "🎵" ';
  const [init] = await check(head + ':INITA^rg-old :body)))', [':INITARG']);
  assert.deepEqual(init.textEdit, {
    range: {start: {line: 0, character: width(head)}, end: {line: 0, character: width(head + ':INITArg-old')}},
    newText: ':INITARG',
  });
  await check('(defclass entry () ((body :reader get-body :initform nil :^',
    [':reader', ':writer', ':accessor', ':initarg', ':type'], [':initform']);
  await check('(defclass entry () ((body :allocation :^)))', [':instance', ':class'], [':initarg']);
  await check('(defclass entry () () (:documentation "x") (:^))',
    [':metaclass', ':default-initargs'], [':documentation', ':report']);
  await check('(define-condition broken () () (:^))', [':report', ':documentation'], [':metaclass']);
  const [meta] = await check('(defclass entry () () :met^)', [':metaclass']);
  assert.equal(meta.textEdit.newText, '(:metaclass )');
  const includes = await check('(defstruct (point :in^) x)', [':include', ':initial-offset']);
  assert.equal(includes.find(x => x.label === ':include').textEdit.newText, '(:include )');
  await check('(defstruct (point (:constructor new-point) (:^)) x)',
    [':constructor', ':include', ':named', ':type']);
  await check('(defstruct (point (:type list) :^) x)', [':named'], [':type', ':print-object']);
  await check('(defstruct (point (:type vector) (:^)) x)', [':include'], [':type', ':print-function']);
  await check('(defstruct (point (:include base (x 1 :^))) y)', [':type', ':read-only']);
  await check('(defstruct point (x 1 :type integer :^))', [':read-only'], [':type', ':initarg']);
  await check('(declaim (^))', ['declaration', 'optimize', 'ftype'], ['ignore']);
  await check('(defun f (x) (declare (ig^)) x)', ['ignore', 'ignorable']);
  await check('(let (x) (declare (optimize (speed 3) (^))) x)',
    ['safety', 'space', 'compilation-speed', 'debug'], ['speed']);
  await check('(DECLAIM (OPTIMIZE SP^))', ['SPEED', 'SPACE']);
  await check('(defun f (x &^))', ['&optional', '&rest', '&key', '&aux'], ['&allow-other-keys']);
  await check('(lambda (x &optional y &^))', ['&rest', '&key'], ['&optional']);
  await check('(flet ((aux (x &rest rest &^))) nil)', ['&key', '&aux'], ['&rest']);
  await check('(defgeneric g (x &key y &^))', ['&allow-other-keys'], ['&aux', '&rest', '&key']);
  for (const input of [
    '(defclass item () ((x :initform :^)))', '(defstruct item (x :^))',
    '(defun f (x &rest &^))', '(defun f (x) (declare (optimize (speed ^))) x)',
    '(defmacro m (&^))', '(defun f (x) (list &^))',
    "(quote (defclass a () ((name :^))))", '#(defclass a () ((name :^)))',
    '(template (defclass a () ((x :^))))',
    '(macrolet ((defclass (&rest args))) (defclass a () ((x :^))))',
    '(defpackage :fresh (:use :cl) (:shadow :defclass)) (in-package :fresh) (defclass x () ((a :^)))',
  ]) {
    assert.deepEqual(await check(input, []), [], input);
  }
  close(uri);
}
