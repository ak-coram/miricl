import assert from 'node:assert/strict';

export default async function({open, change, close, request, capabilities}) {
  const uri = 'file:///loop-completion.lisp';
  const width = text => capabilities.positionEncoding === 'utf-8' ? Buffer.byteLength(text)
    : capabilities.positionEncoding === 'utf-32' ? [...text].length : text.length;
  let version = 1;
  open(uri, '');
  async function complete(input) {
    const character = width(input.slice(0, input.indexOf('^')));
    change(uri, input.replace('^', ''), ++version);
    const result = await request('textDocument/completion', {
      textDocument: {uri}, position: {line: 0, character},
    });
    return result?.items ?? [];
  }
  async function keywords(input, offered, absent = []) {
    const items = (await complete(input)).filter(item => item.kind === 14);
    for (const word of offered) assert(items.some(item => item.label === word), input + ' needs ' + word);
    for (const word of absent) assert(!items.some(item => item.label === word), input + ' excludes ' + word);
    return items;
  }
  const head = '(cl:loop with x = "🎵" for i ';
  const [from] = await keywords(head + ':FR^om-old 0)', [':FROM']);
  assert.equal(from.textEdit.newText, ':FROM');
  assert.deepEqual(from.textEdit.range, {
    start: {line: 0, character: width(head)}, end: {line: 0, character: width(head + ':FRom-old')},
  });
  assert(from.documentation);
  await keywords('(loop ^)', ['named', 'for', 'with', 'repeat'], ['into', 'else']);
  await keywords('(LOOP :FOR X ^)', [':IN', ':ON', ':ACROSS', ':FROM', ':OF-TYPE'], [':COLLECT']);
  await keywords('(loop for x downfrom n ^)', ['downto', 'above', 'by'], ['from', 'below', 'upto']);
  await keywords('(loop for x from 1 below n by 2 ^)', ['collect', 'and'], ['from', 'below', 'by']);
  await keywords('(loop for x = 1 th^', ['then']);
  await keywords('(loop for key being each hash-^)', ['hash-key', 'hash-values']);
  await keywords('(loop for key being each hash-key ^)', ['in', 'of'], ['using']);
  await keywords('(loop for key being each hash-key of table us^)', ['using']);
  await keywords('(loop for x in xs when x ^)', ['collect', 'return'], ['else', 'for', 'while']);
  await keywords('(loop for x in xs when x collect x ^)', ['and', 'else', 'end', 'into'], ['for']);

  const control = '(format t "🎵 ~~ ~';
  const [a] = await keywords(control + '^" x)', ['~A', '~S', '~D', '~%']);
  assert.equal(a.textEdit.newText, '~A');
  assert.equal(a.textEdit.range.start.character, width(control) - 1);
  assert.equal(a.textEdit.range.end.character, width(control));
  await keywords('(formatter "~^', ['~A', '~S']);
  for (const input of ['(format t "~~^")', '(format t "~/p:~^/")', '(format t "~\'~^D")',
    '(format nil "~A" "~^")', "'(format nil \"~^\")", '(flet ((format () nil)) (format nil "~^"))']) {
    assert.deepEqual(await complete(input), [], input);
  }

  // Expression positions keep lexical and ordinary symbol completions.
  for (const [source, name] of [
    ['(let ((samples nil)) (loop for x in samp^ collect x))', 'samples'],
    ['(loop for candidate in xs collect cand^)', 'candidate'],
    ['(loop with accumulator = 0 for x in xs do (print accumu^))', 'accumulator'],
    ['(loop for x in xs count x into hits finally (return hit^))', 'hits'],
  ]) {
    const items = await complete(source);
    assert(items.some(item => item.label === name), source);
    assert(!items.some(item => item.kind === 14), source);
  }
  const parallel = await complete('(loop for parallel-item in xs and other in parallel-i^)');
  assert(!parallel.some(item => item.label === 'parallel-item'));
  for (const source of [
    '(loop for x in xs collect co^)',
    '(loop for x in xs |CO^|)',
    '(loop for x custom-path co^)',
    '(loop (print x) co^)',
    "'(loop for x in xs co^)",
    '#((loop for x in xs co^))',
    '(macrolet ((loop (&rest clauses) clauses)) (loop for x in xs co^))',
    '(defpackage :loop-test (:use :cl) (:shadow :loop)) (in-package :loop-test) (loop for x in xs co^)',
  ]) {
    const items = await complete(source);
    assert(!items.some(item => item.kind === 14), source);
  }
  close(uri);
}
