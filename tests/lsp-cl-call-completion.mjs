import assert from 'node:assert/strict';

export default async function({open, change, close, request, pull, capabilities}) {
  const uri = 'file:///call-client.lisp', provider = 'file:///call-provider.lisp';
  const width = text => capabilities.positionEncoding === 'utf-8' ? Buffer.byteLength(text)
    : capabilities.positionEncoding === 'utf-32' ? [...text].length : text.length;
  let version = 1;
  open(uri, '');
  async function query(input, method = 'completion') {
    const character = width(input.slice(0, input.indexOf('^')));
    change(uri, input.replace('^', ''), ++version);
    return request('textDocument/' + method, {textDocument: {uri}, position: {line: 0, character}});
  }
  async function check(input, offered, absent = []) {
    const items = (await query(input))?.items.filter(item => item.kind === 14) ?? [];
    for (const word of offered) assert(items.some(item => item.label === word), input + ' needs ' + word);
    for (const word of absent) assert(!items.some(item => item.label === word), input + ' excludes ' + word);
    return items;
  }
  async function active(input, wanted) {
    const result = await query(input, 'signatureHelp');
    const info = result?.signatures[result.activeSignature];
    assert(info?.label.includes(wanted), input);
    assert.equal(info.parameters[info.activeParameter]?.label, wanted, input);
    return info;
  }
  const prefix = '(cl:find "🎵" items ';
  const [start] = await check(prefix + ':STA^rt-old 2)', [':START']);
  assert.deepEqual(start.textEdit, {
    range: {start: {line: 0, character: width(prefix)}, end: {line: 0, character: width(prefix + ':STArt-old')}},
    newText: ':START',
  });
  await check('(find 1 items :start 0 :^)', [':end', ':key', ':test'], [':start']);
  await check('(find 1 items :^ 0 :end 2)', [':start'], [':end']);
  await check('(find 1 items :start 0 :sta^)', [], [':start']);
  await check('(find-if pred items ^)', [':from-end', ':key'], [':test']);
  await check('(read-from-string "x" nil nil :p^', [':preserve-whitespace']);
  await check('(defun local-source (&key option) option) (local-source :o^', [':option']);
  await check('(funcall #\'find 1 items :te^)', [':test', ':test-not']);
  await check("(apply 'find 1 items :s^ 0 nil)", [':start']);
  await check('((lambda (&key read-only) read-only) :^)', [':read-only']);
  await check('(flet ((dispatch (&key ((:run execute) nil) |Quiet| ((external var)) &allow-other-keys)))'
    + ' (dispatch :^))', [':run', ':|Quiet|', ':allow-other-keys'], [':execute', ':external', ':var']);
  await check('(labels ((rec (x &rest rest &key next) (rec x :^))) (rec 0))', [':next']);
  await check('(let ((x (find 1 items :k^))) x)', [':key']);
  for (const input of [
    '(find 1 :^)', '(find 1 items :start :^)', '(read-from-string "x" nil :^)',
    '(funcall f 1 items :^)', '(macrolet ((find (&rest args))) (find 1 items :^))',
    '(opaque (find 1 items :^))', '(let ((find foo :^)))', "'(find 1 items :^)",
    '#((find 1 items :^))', '(find 1 items . (:^))',
    '(defpackage :other (:use :cl) (:shadow :find)) (in-package :other) (find 1 items :^)',
  ]) {
    assert(!(await check(input, [])).length, input);
  }
  const variables = await query('(let ((start-value 1)) (find x items :start start-va^))');
  assert(variables.items.some(item => item.label === 'start-value'));
  await active('(find x items :start 2 :end ^)', 'end');
  await active('(funcall #\'cons a ^)', 'object-2');
  await active('(flet ((join (x &optional (sep ",") &rest extra) x)) (join "a" ^))', '(sep ",")');
  await active('(flet ((join (x &optional sep &rest extra) x)) (join "a" sep 3 ^))', 'extra');

  const definition = '(defun trigger-task (arg &key ((:run action) nil) count) "Dispatch a task." arg)';
  open(provider, definition);
  await check('(trigger-task 1 :^)', [':run', ':count'], [':action']);
  await check('(flet ((trigger-task (&key skip))) (trigger-task :^))', [':skip'], [':run']);
  await check('(flet ((trigger-task (&key skip))) (funcall #\'trigger-task :^))', [':skip'], [':run']);
  await check("(flet ((trigger-task (&key skip))) (funcall 'trigger-task 1 :^))", [':run'], [':skip']);
  await check('(flet ((trigger-task (&key skip) (trigger-task 1 :^))) nil)', [':run'], [':skip']);
  const info = await active('(trigger-task 1 :count 3 :run ^)', '((:run action) nil)');
  assert(info.documentation.includes('Dispatch a task.'));
  // Only the provider changes. The accepted name must invalidate both
  // the direct and the forwarded calls despite the identical arity.
  change(uri, "(trigger-task 1 :count 2) (apply #'trigger-task 3 '(:count 4))", ++version);
  const unknown = async () => (await pull(uri)).filter(x => x.code === 'unknown-keyword');
  assert.deepEqual(await unknown(), []);
  change(provider, definition.replace('count', 'repeat-count'), 2);
  assert.equal((await unknown()).length, 2);
  await check('(trigger-task 1 :^)', [':repeat-count'], [':count']);
  close(provider);
  await check('(trigger-task 1 :^)', [], [':run', ':repeat-count']);
  close(uri);
}
